# Local report inputs and data products. No function here makes network requests.
qc_report_local_path <- function(path, what) {
  if (!is.character(path) || length(path)!=1L || is.na(path) || !nzchar(path) ||
      grepl("^[A-Za-z][A-Za-z0-9+.-]*://|^[|]|^(\\\\\\\\|//)",path))
    stop(what," must be a local filesystem path.",call.=FALSE)
  path.expand(path)
}

qc_report_read <- function(responses, format) {
  removed <- 0L; time_zone <- NULL
  if(is.data.frame(responses)) return(list(data=responses,metadata_rows=removed))
  path <- qc_report_local_path(responses,"responses")
  if(!file.exists(path) || dir.exists(path))stop("Response file does not exist.",call.=FALSE)
  extension <- tolower(sub("^.*\\.","",basename(path)))
  if(extension=="rds") {
    d<-readRDS(path)
    if(!is.data.frame(d))stop("RDS responses must contain a data frame.",call.=FALSE)
    return(list(data=tibble::as_tibble(d),metadata_rows=removed))
  }
  if(extension %in% c("sav","zip"))
    stop("Unsupported response file format: ",extension,
         "; import locally as a data frame or supply a CSV/RDS file.",call.=FALSE)
  excel<-extension %in% c("xlsx","xls")
  if(excel) {
    if(!requireNamespace("readxl",quietly=TRUE))
      stop("Excel responses require the optional readxl package; install.packages('readxl'), or export CSV.",call.=FALSE)
    d<-as.data.frame(readxl::read_excel(path,col_types="text",.name_repair="minimal"),check.names=FALSE)
    if(any(!nzchar(names(d))) || anyDuplicated(names(d)))
      stop("Response column names must be nonempty and unique.",call.=FALSE)
    # Excel stores date-times as day serials; convert date-named serial columns to text.
    for(col in grep("date|time",names(d),ignore.case=TRUE,value=TRUE)) {
      x<-d[[col]];v<-suppressWarnings(as.numeric(x));used<-!is.na(x) & nzchar(trimws(x))
      serial<-used & !is.na(v) & v>20000 & v<80000
      if(any(serial) && sum(serial)>=sum(used)-2L)
        d[[col]][serial]<-format(as.POSIXct(round(v[serial]*86400),origin="1899-12-30",tz="UTC"),"%Y-%m-%d %H:%M:%S")
    }
  } else {
  needs_validation<-FALSE
  d<-withCallingHandlers(data.table::fread(path,sep=",",header=TRUE,colClasses="character",
    na.strings="NA",strip.white=FALSE,blank.lines.skip=TRUE,check.names=FALSE,
    encoding="UTF-8",data.table=FALSE,showProgress=FALSE),warning=function(w)
      stop("Response CSV could not be read completely; check encoding and quoting.",call.=FALSE))
  # fread retains doubled CSV quotes; base read.csv unescapes them, including
  # Qualtrics ImportId JSON and verbatim quoted answers. Preserve that contract.
  names(d)<-gsub('""','"',names(d),fixed=TRUE)
  for(col in names(d)) {
    x<-d[[col]]
    if(any(grepl('"',x,fixed=TRUE),na.rm=TRUE)) {
      # An unmatched quote can be accepted literally by fread. Let the strict
      # base reader validate such ambiguous input instead of accepting damage.
      if(any(grepl('"',gsub('""',"",x,fixed=TRUE),fixed=TRUE),na.rm=TRUE))needs_validation<-TRUE
      x<-gsub('""','"',x,fixed=TRUE)
    }
    if(any(grepl("\r",x,fixed=TRUE),na.rm=TRUE))x<-gsub("\r+\n","\n",x)
    x[!is.na(x) & x=="NA"]<-NA_character_
    d[[col]]<-x
  }
  if(needs_validation) {
    # Preserve UTF-8 bytes even when options(encoding="UTF-8") would ask file()
    # to transcode into a C/legacy locale and stop part-way through a response file.
    connection<-file(path,open="rt",encoding="native.enc")
    on.exit(close(connection),add=TRUE)
    d <- withCallingHandlers(utils::read.csv(connection,check.names=FALSE,
      stringsAsFactors=FALSE,colClasses="character",encoding="UTF-8"),warning=function(w) {
        stop("Response CSV could not be read completely; check encoding and quoting.",call.=FALSE)
      })
  }
  }
  if(format!="generic" && (format=="qualtrics" || "ResponseId" %in% names(d))) {
    json <- vapply(seq_len(min(2L,nrow(d))),function(i)
      any(grepl('^[[:space:]]*\\{[[:space:]]*"ImportId"',as.character(d[i,,drop=FALSE]))),FALSE)
    # Some Qualtrics Excel exports keep only the question-text row (no ImportId row).
    text_row <- excel & "ResponseId" %in% names(d) &
      grepl("^[[:space:]]*Response[[:space:]]*ID[[:space:]]*$",as.character(d[["ResponseId"]][seq_along(json)]),ignore.case=TRUE)
    imported <- json | text_row
    if(any(imported)) {
      removed <- max(which(imported))
      # Qualtrics records the export time zone in the ImportId row, e.g. "timeZone":"America/Denver".
      if(any(json)) {
        zone<-regmatches(as.character(d[which(json)[1],,drop=FALSE]),regexpr('"timeZone"[[:space:]]*:[[:space:]]*"[^"]+"',as.character(d[which(json)[1],,drop=FALSE])))
        if(length(zone))time_zone<-sub('^.*"([^"]+)"$',"\\1",zone[1])
      }
      if(!excel && requireNamespace("qualtRics",quietly=TRUE)) {
        parsed<-suppressMessages(qualtRics::read_survey(path,strip_html=FALSE))
        raw<-d[-seq_len(removed),,drop=FALSE]
        if(nrow(parsed)!=nrow(raw) || !setequal(names(parsed),names(raw)))
          stop("Qualtrics reader changed response rows or column names; check the export format.",call.=FALSE)
        # Keep original strings (IDs/codes can have leading zeros); setup performs
        # explicit numerical recoding. qualtRics supplies the export metadata.
        for(col in names(raw))attr(raw[[col]],"label")<-attr(parsed[[col]],"label")
        d<-raw
        attr(d,"qc_column_map")<-qualtRics::extract_colmap(parsed)
      } else {
        raw<-d[-seq_len(removed),,drop=FALSE]
        if(!json[1])for(col in names(raw))attr(raw[[col]],"label")<-d[[col]][1]
        d<-raw
      }
    }
  }
  list(data=tibble::as_tibble(d),metadata_rows=removed,time_zone=time_zone)
}

qc_report_destination <- function(output_dir) {
  path <- qc_report_local_path(output_dir,"output_dir")
  if(!grepl("^([A-Za-z]:[/\\\\]|/)",path))path<-file.path(getwd(),path)
  path <- normalizePath(path,winslash="/",mustWork=FALSE)
  ancestor <- path
  repeat {
    if(file.exists(file.path(ancestor,".git")))
      stop("Reports contain private respondent data; choose output_dir outside a Git working tree.",call.=FALSE)
    parent<-dirname(ancestor)
    if(identical(parent,ancestor))break
    ancestor<-parent
  }
  path
}

qc_report_ledger <- function(flags) {
  tibble::as_tibble(flags[c("respondent_id","source","decision","reasons",grep("^flag_",names(flags),value=TRUE),
    intersect(c("decision_explanation","evidence_timing","evidence_content","evidence_platform","evidence_family_count","context_count","review_context"),names(flags)))])
}

qc_report_families <- function(flags, speeder_rule="48pct_median", duplicate_respondent_strong=FALSE) {
  f <- flags[grep("^flag_", names(flags))]
  # Any flag value that is not clearly TRUE counts as FALSE (NA, or text such as "1"/"yes" handled explicitly).
  f[] <- lapply(f, qc_as_flag)
  underlying_device <- intersect(c("flag_shared_ip","flag_duplicate_respondent","flag_ballot_box_stuffing"),names(f))
  same_cols <- union(intersect("flag_same_device",names(f)),underlying_device)
  same <- if(length(same_cols)) rowSums(as.matrix(f[same_cols]))>0 else rep(FALSE,nrow(flags))
  f$flag_same_device <- same
  flags$flag_same_device <- same
  selected <- paste0("flag_speeder_", speeder_rule)
  timing <- intersect(c(selected, "flag_relative_speed", "flag_reading_speed", "flag_page_engagement", "flag_mouse_sparse", "flag_fast_first_click"), names(f))
  platform <- grep("^flag_(recaptcha|relevant|duplicate_respondent|ballot|platform|private_browser|device_cluster|hosting_ip|same_device)", names(f), value = TRUE)
  identity <- grep("^flag_(ip|location|shared_ip|outside_location)", names(f), value = TRUE)
  weak_platform <- intersect(c("flag_same_device","flag_private_browser","flag_device_cluster"),names(f))
  strong_platform <- setdiff(c(platform,identity),c(weak_platform,underlying_device))
  content <- setdiff(names(f), c(grep("^flag_speeder", names(f), value=TRUE), timing, platform, identity, "flag_night_start", "flag_ai_style"))
  content <- content[!grepl("^flag_straightlined_|^flag_context_|^flag_straightlining_slider$", content)]
  count <- function(cols) if (length(cols)) rowSums(as.matrix(f[cols])) else rep(0L,nrow(flags))
  t <- count(timing); c <- count(content)
  strong_duplicate <- if(duplicate_respondent_strong) count(intersect("flag_duplicate_respondent",names(f)))>0 else rep(FALSE,nrow(flags))
  # The override upgrades the same-device group rather than counting it twice.
  strong <- count(strong_platform) + strong_duplicate
  weak <- count(setdiff(weak_platform,"flag_same_device")) + (same & !strong_duplicate)
  p <- strong + ifelse(strong>0,weak,as.integer(weak>=2))
  weak_night <- count(intersect("flag_night_start",names(f)))
  weak_ai <- count(intersect("flag_ai_style",names(f)))
  t <- t + weak_night * (t > 0); c <- c + weak_ai * (c > 0)
  data.frame(Timing=t>0, Content=c>0, Platform=p>0)
}

qc_report_audit <- function(ledger, speeder_rule="48pct_median", duplicate_respondent_strong=FALSE) {
  family<-qc_report_families(ledger,speeder_rule,duplicate_respondent_strong)
  labels<-apply(family,1,function(x)paste(c("Timing","Content","Platform/Identity")[x],collapse=" + "))
  slider<-if("flag_straightlining_slider" %in% names(ledger))qc_as_flag(ledger$flag_straightlining_slider) else rep(FALSE,nrow(ledger))
  labels[!nzchar(labels)]<-ifelse(slider[!nzchar(labels)],"Slider straightlining only","Context only")
  chosen<-ledger$decision %in% c("remove","review")
  source<-as.character(ledger$source);source[is.na(source)]<-"(missing)"
  counts<-data.frame(source=character(),decision=character(),combination=character(),n=integer())
  if(any(chosen))counts<-stats::aggregate(list(n=rep(1L,sum(chosen))),
    list(source=source[chosen],decision=ledger$decision[chosen],combination=labels[chosen]),sum)
  counts<-counts[order(match(counts$decision,c("remove","review")),counts$combination,counts$source),,drop=FALSE]
  rownames(counts)<-NULL
  mapping<-unique(data.frame(decision=ledger$decision[chosen],reasons=ledger$reasons[chosen],
                            combination=labels[chosen],stringsAsFactors=FALSE))
  list(counts=counts,mapping=mapping)
}

qc_report_flow <- function(flags, retain) {
  source <- as.character(flags$source);source[is.na(source)]<-"(missing)"
  levels <- sort(unique(source))
  rows <- lapply(seq_along(levels),function(i) {
    at<-which(source==levels[i])
    data.frame(panel=sprintf("S%02d",i),source=levels[i],input=length(at),
      keep=sum(flags$decision[at]=="keep"),review=sum(flags$decision[at]=="review"),
      remove=sum(flags$decision[at]=="remove"),retained=sum(retain[at]),stringsAsFactors=FALSE)
  })
  do.call(rbind,rows)
}

qc_report_weight_values <- function(x, flags, field) {
  if(is.character(x) && length(x)==1L && x %in% names(flags))return(suppressWarnings(as.numeric(as.character(flags[[x]]))))
  if(is.data.frame(x)) {
    if(!all(c("respondent_id",field) %in% names(x)) || anyNA(x$respondent_id) || anyDuplicated(x$respondent_id))
      stop("Weight tables require unique respondent_id and ",field," columns.",call.=FALSE)
    return(suppressWarnings(as.numeric(as.character(x[[field]][match(flags$respondent_id,x$respondent_id)]))))
  }
  if(!is.numeric(x))stop("Weights/probabilities must be numeric, a column name, or an ID-keyed table.",call.=FALSE)
  if(!is.null(names(x))) {
    if(anyDuplicated(names(x)))stop("Weight vector names must be unique respondent IDs.",call.=FALSE)
    return(unname(x[match(as.character(flags$respondent_id),names(x))]))
  }
  if(length(x)!=nrow(flags))stop("Unnamed weights/probabilities must align with every input row; otherwise supply IDs.",call.=FALSE)
  x
}

qc_report_weighting <- function(flags, retain, weighting) {
  data <- flags[retain,,drop=FALSE]
  empty <- list(status="unweighted",description="Unweighted; no weighting inputs supplied.",
                kish_design_effect=NA_real_,effective_sample_size=NA_real_,data=data,settings=list())
  if(is.null(weighting) || (is.list(weighting) && !length(weighting)))return(empty)
  allowed<-c("weights","probability","trim","sample_margins","population_margins")
  if(!is.list(weighting) || is.null(names(weighting)) || anyDuplicated(names(weighting)) ||
     any(!names(weighting) %in% allowed))stop("Unknown weighting specification.",call.=FALSE)
  if(!is.null(weighting$weights) && !is.null(weighting$probability))stop("Supply weights or probabilities, not both.",call.=FALSE)
  margins<-!is.null(weighting$sample_margins) || !is.null(weighting$population_margins)
  if(margins && (is.null(weighting$sample_margins) || is.null(weighting$population_margins)))
    stop("Calibration requires both sample_margins and population_margins.",call.=FALSE)
  supplied<-!is.null(weighting$weights) || !is.null(weighting$probability) || margins
  if(!supplied)stop("Weighting requires weights, response probabilities or calibration margins.",call.=FALSE)
  if(!nrow(data)) {
    empty$description<-"Unweighted; no retained rows were available for weighting."
    return(empty)
  }
  if("qc_weight" %in% names(data))stop("Input qc_weight would clash with generated weights; rename that input column.",call.=FALSE)
  settings<-list()
  if(!is.null(weighting$probability)) {
    p<-qc_report_weight_values(weighting$probability,flags,"response_probability")[retain]
    trim<-if(is.null(weighting$trim))c(.01,.99) else weighting$trim
    w<-qc_weights(p,respondent_id=data$respondent_id,trim=trim,data=data,
                  sample_margins=weighting$sample_margins,population_margins=weighting$population_margins)$weights$weight
    description<-paste0("Inverse response-probability weights, trimmed at quantiles ",paste(trim,collapse=" and "),
                        "; normalised to mean one",if(margins)" and calibrated to caller-supplied margins." else ".")
    settings<-list(trim=trim,normalisation="mean one")
  } else {
    w<-if(is.null(weighting$weights))rep(1,nrow(data)) else qc_report_weight_values(weighting$weights,flags,"weight")[retain]
    if(anyNA(w) || any(!is.finite(w) | w<=0))stop("Retained weights must be finite and positive.",call.=FALSE)
    if(!is.null(weighting$trim))stop("Trimming applies to probability-derived weights; supplied design weights are preserved.",call.=FALSE)
    description<-if(is.null(weighting$weights))"Calibration to caller-supplied population margins from equal base weights (not estimated response probabilities)." else "Caller-supplied weights used as provided."
    if(margins) {
      frame<-as.data.frame(data);frame$.qc_report_weight<-w
      design<-survey::svydesign(ids=~1,weights=~.qc_report_weight,data=frame)
      design<-survey::rake(design,sample.margins=weighting$sample_margins,population.margins=weighting$population_margins)
      w<-as.numeric(stats::weights(design))
      if(!is.null(weighting$weights))description<-"Caller-supplied base weights calibrated to caller-supplied population margins."
    }
  }
  if(anyNA(w) || any(!is.finite(w) | w<=0))stop("Weighting produced invalid retained weights.",call.=FALSE)
  data$qc_weight<-w
  effect<-mean(w^2)/mean(w)^2
  list(status="weighted",description=description,kish_design_effect=effect,
       effective_sample_size=length(w)/effect,data=data,settings=settings)
}

qc_report_write_csv <- function(x,path) {
  data.table::fwrite(x,path,na="NA",quote="auto",logical01=FALSE,dateTimeAs="write.csv",bom=FALSE)
}
