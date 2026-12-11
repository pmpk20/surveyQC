# Local preparation proposals. Printed output contains field names, never answers.
qc_setup_label <- function(x) qc_setup_qsf_label(x)

qc_setup_scale <- function(x, labels=NULL) {
  if(!is.null(labels)) {
    if(!is.numeric(labels) || is.null(names(labels)) || anyDuplicated(qc_setup_label(names(labels))))
      stop("labels must be a named numeric vector with unique labels.",call.=FALSE)
    return(stats::setNames(as.numeric(labels),qc_setup_label(names(labels))))
  }
  x<-unique(as.character(x))
  values<-unique(qc_setup_label(x[!is.na(x) & nzchar(trimws(x))]))
  # Infer a common English five- or seven-point agreement scale only.
  map<-c("strongly disagree"=1,"disagree"=2,"neither agree nor disagree"=3,
         "neither disagree nor agree"=3,"neutral"=3,"agree"=4,"strongly agree"=5)
  if(any(values %in% c("somewhat agree","somewhat disagree","slightly agree","slightly disagree")))
    map<-c("strongly disagree"=1,"disagree"=2,"somewhat disagree"=3,"slightly disagree"=3,
           "neither agree nor disagree"=4,"neither disagree nor agree"=4,"neutral"=4,
           "somewhat agree"=5,"slightly agree"=5,"agree"=6,"strongly agree"=7)
  c(map,"don t know"=NA_real_,"dont know"=NA_real_,"do not know"=NA_real_,
    "not applicable"=NA_real_,"prefer not to say"=NA_real_)
}

qc_setup_field_key <- function(x)gsub("[^a-z0-9]","",tolower(x))

qc_setup_aliases <- function(d) {
  fields<-c("ResponseId","Duration (in seconds)","StartDate","IPAddress","LocationLatitude","LocationLongitude",
    "Q_RecaptchaScore","Q_DuplicateRespondent","Q_BallotBoxStuffing","Q_RelevantIDDuplicate",
    "Q_RelevantIDDuplicateScore","Q_RelevantIDFraudScore","Q_PrivateBrowserDetected",
    "MetaInfo_Operating System","MetaInfo_Resolution","MetaInfo_Browser","MetaInfo_Version","PageLog")
  key<-qc_setup_field_key(names(d));added<-character()
  for(field in fields)if(!field %in% names(d)) {
    at<-which(key==qc_setup_field_key(field))
    if(length(at)==1L){d[[field]]<-d[[at]];added<-c(added,field)}
  }
  list(data=d,added=added)
}

qc_setup_mostly_numeric <- function(x) {
  # Trim and convert each distinct value once, then map back to every row.
  distinct<-unique(x);position<-match(x,distinct)
  text<-trimws(as.character(distinct))
  answered<-!is.na(text) & nzchar(text)
  numeric<-answered & !is.na(suppressWarnings(as.numeric(text)))
  if(!any(answered[position]))return(FALSE)
  mean(numeric[position][answered[position]])>=.8
}

# Local start hour for the night-start check: NA (check off) unless both the export
# zone and each respondent's zone are known. Base R converts; lutz maps coordinates.
qc_setup_local_hours <- function(d, columns, export_zone, local_zone) {
  n<-nrow(d);off<-function(why)list(hours=rep(NA_integer_,n),note=paste0("night-start check off: ",why))
  col<-columns$start_time
  if(is.null(col) || !col %in% names(d))return(off("no start time column"))
  x<-d[[col]]
  if(inherits(x,"POSIXt") && is.null(export_zone) && nzchar(c(attr(x,"tzone"),"")[1]))export_zone<-attr(x,"tzone")[1]
  if(is.null(export_zone))export_zone<-local_zone
  if(is.null(export_zone))
    return(off("export time zone unknown; set time_zone= (and export_time_zone= if the export uses another zone)"))
  start<-if(inherits(x,"POSIXt"))x else suppressWarnings(as.POSIXct(as.character(x),tz=export_zone,format="%Y-%m-%d %H:%M:%S"))
  zones<-rep(if(is.null(local_zone))NA_character_ else local_zone,n);how<-if(is.null(local_zone))character() else paste0("time_zone ",local_zone)
  lat<-if(!is.null(columns$latitude) && columns$latitude %in% names(d))suppressWarnings(as.numeric(d[[columns$latitude]])) else rep(NA_real_,n)
  lon<-if(!is.null(columns$longitude) && columns$longitude %in% names(d))suppressWarnings(as.numeric(d[[columns$longitude]])) else rep(NA_real_,n)
  ok<-is.finite(lat) & is.finite(lon) & abs(lat)<=90 & abs(lon)<=180
  if(any(ok) && requireNamespace("lutz",quietly=TRUE)) {
    found<-suppressWarnings(lutz::tz_lookup_coords(lat[ok],lon[ok],method="fast",warn=FALSE))
    found[!found %in% OlsonNames()]<-NA_character_
    zones[which(ok)[!is.na(found)]]<-found[!is.na(found)]
    how<-c(paste0("coordinates via lutz for ",sum(!is.na(found))," respondents"),if(length(how))paste0(how," otherwise"))
  }
  if(all(is.na(zones)))return(off("respondents' time zone unknown; set time_zone= or install lutz to use coordinates"))
  hours<-rep(NA_integer_,n)
  for(z in unique(zones[!is.na(zones)])){i<-which(zones==z);hours[i]<-as.integer(format(start[i],"%H",tz=z))}
  list(hours=hours,note=paste0("night-start uses local hours: export zone ",export_zone,"; respondent zones from ",paste(how,collapse=", ")))
}

qc_config_resolve <- function(config, supplied, inherited) {
  for(name in names(inherited))if(!name %in% supplied)inherited[name]<-list(config[[name]])
  inherited
}

#' Propose and prepare survey QC inputs locally
#'
#' Review the printed proposal before running QC. Generic guesses cannot establish
#' item polarity or substantive suitability for straightlining. Inferred text needs
#' at least max(20, 1% of rows) answered responses. Explicit open_text overrides
#' that coverage rule. Generic text requires at least 30% distinct answers and a
#' mean of 3 words. Zero-modal count-like grids are not guessed. ItemN/ItemN_Label
#' suffixes are recognised; quiz/check/test/attention stems are excluded. Numeric
#' batteries with at least 4 items, values within 0-100 and a maximum above 11 are
#' guessed as sliders for straightlining only; verify the actual response scale.
#' Raw QSF proposals use live survey-flow questions and record positional matrix
#' column fallbacks when choice-ID columns are incomplete.
#' @param responses Data frame or local CSV/RDS/XLSX/XLS export path (RDS must contain a data frame).
#'   Excel input requires optional readxl. Qualtrics metadata rows are removed.
#' @param qsf Local QSF path, qsf_raw or surveyBurden parsed catalogue. A raw QSF
#'   retains export tags and exact recodes; parsed catalogues can lack these.
#' @param include_unfinished Keep explicitly unfinished responses when TRUE. The default
#'   excludes Finished/finished values FALSE (or 0); missing/unknown values remain.
#' @param source Source column name, or one panel label. NULL preserves the mapped
#'   source; if absent an explicit unspecified group is proposed.
#' @param missing_codes Codes treated as missing, default -99, -98 and -97.
#' @param labels Optional named numeric vector mapping other response labels.
#' @param ... Reserved; unknown arguments are rejected.
#' @param columns Optional qc_columns() map; inferred from standard names otherwise.
#' @param grids,reversed,open_text,page_times Optional explicit overrides of proposed
#'   inputs. SurveyEngine display/submit columns are detected in responses or a
#'   wide page_times data frame. Reversed items require explicit knowledge, never guessed from values.
#' @param time_zone Respondents' time zone (Olson name, e.g. "Europe/London"), used
#'   for the night-start check when coordinates cannot give one. With the optional
#'   lutz package and latitude/longitude, each respondent's zone comes from their
#'   coordinates and time_zone fills gaps.
#' @param export_time_zone Time zone of the exported start times. Defaults to the
#'   zone in a Qualtrics ImportId row, then to time_zone. If the export zone or the
#'   respondents' zone is unknown, the night-start check is switched off with a note.
#'   Date-times already parsed (POSIXct) keep their own zone; qualtRics::read_survey()
#'   labels times UTC unless its time_zone argument is set.
#' @return A qc_config list containing prepared responses, columns, grids, reversed,
#'   open_text, page_times, qsf, and a field-only proposal. Inferred slider grids
#'   carry a straightlining_only attribute; preserve it to exclude other grid checks. qc_run() and qc_report()
#'   accept the object; explicitly supplied arguments override its settings.
#' @examples
#' d <- data.frame(respondent_id = paste0("case", 1:40),
#'                 attitude_1 = rep(1:5, 8), attitude_2 = rep(5:1, 8),
#'                 attitude_3 = rep(1:5, 8))
#' cfg <- qc_setup(d)
#' names(cfg$grids)
#' @export
qc_setup <- function(responses, qsf=NULL, source=NULL, missing_codes=c(-99,-98,-97),
                     labels=NULL, ..., columns=NULL, grids=NULL, reversed=NULL,
                     open_text=NULL, page_times=NULL, include_unfinished=FALSE,
                     time_zone=NULL, export_time_zone=NULL) {
  for(zone in list(time_zone,export_time_zone))if(!is.null(zone) &&
    (!is.character(zone) || length(zone)!=1L || is.na(zone) || !zone %in% OlsonNames()))
    stop("time_zone and export_time_zone must each be one Olson time-zone name, e.g. \"Europe/London\".",call.=FALSE)
  if(length(list(...)))stop("Unknown qc_setup arguments; use columns, grids, reversed, open_text or page_times.",call.=FALSE)
  imported<-qc_report_read(responses,"auto");aliased<-qc_setup_aliases(imported$data);d<-aliased$data
  if(!is.logical(include_unfinished) || length(include_unfinished)!=1L || is.na(include_unfinished))
    stop("include_unfinished must be TRUE or FALSE.",call.=FALSE)
  unfinished_removed<-0L
  finished<-which(qc_setup_field_key(names(d))=="finished")
  if(!include_unfinished && length(finished)==1L) {
    status<-tolower(trimws(as.character(d[[finished]])))
    exclude<-!is.na(status) & status %in% c("false","0")
    unfinished_removed<-sum(exclude);d<-d[!exclude,,drop=FALSE]
    excluded_rows<-aliased$data[exclude,,drop=FALSE]
  }
  if(is.null(columns)) {
    columns<-if("ResponseId" %in% names(d))qc_columns_qualtrics() else qc_columns()
    for(role in names(columns))if(!is.null(columns[[role]]) && !columns[[role]] %in% names(d)) {
      candidates<-switch(role,latitude=c("latitude","LocationLatitude"),longitude=c("longitude","LocationLongitude"),
        duration_seconds=c("duration_seconds","Duration (in seconds)","DURATION"),start_time=c("start_time","StartDate"),
        ip_address=c("ip_address","IPAddress"),respondent_id=c("respondent_id","ResponseId","case_id","CASE","lfdn","RID"),character())
      found<-intersect(candidates,names(d));if(length(found))columns[[role]]<-found[1]
    }
  }
  if(is.null(columns$respondent_id) || !columns$respondent_id %in% names(d))
    stop("Respondent ID column not found; supply columns=qc_columns(respondent_id=...).",call.=FALSE)
  if(unfinished_removed && !is.null(page_times)) {
    timing_id<-if("respondent_id" %in% names(page_times))"respondent_id" else columns$respondent_id
    if(timing_id %in% names(page_times))page_times<-page_times[!as.character(page_times[[timing_id]]) %in%
      as.character(excluded_rows[[columns$respondent_id]]),,drop=FALSE]
  }
  notes<-data.frame(column=character(),reason=character(),stringsAsFactors=FALSE)
  note<-function(col,why)notes[nrow(notes)+1L,]<<-list(col,why)
  if(unfinished_removed)note(names(d)[finished],paste0("excluded ",unfinished_removed," explicitly unfinished responses; include_unfinished=TRUE retains them"))
  for(col in aliased$added)note(col,"recognised snake_case/normalised Qualtrics field alias")
  if(!is.null(labels))qc_setup_scale(character(),labels)
  # Retain Qualtrics column labels for conservative generic proposals.
  field_labels<-vapply(d,function(x) {v<-attr(x,"label");if(is.null(v))"" else paste(v,collapse=" ")},"")
  for(col in names(d)) {
    x<-d[[col]]
    if(!is.atomic(x) || inherits(x,c("POSIXt","Date")))next
    # Test each distinct value once, then map back (much faster on long columns).
    values<-unique(x);coded<-values[!is.na(values) & trimws(as.character(values)) %in% as.character(missing_codes)]
    missing<-x %in% coded
    if(any(missing)){d[[col]][missing]<-NA;note(col,"recoded missing_codes to NA")}
  }
  numeric_fields<-unique(c(columns$duration_seconds,columns$latitude,columns$longitude,
    "Q_RecaptchaScore","Q_RelevantIDDuplicateScore","Q_RelevantIDFraudScore"))
  numeric_fields<-union(numeric_fields,names(d)[qc_setup_field_key(names(d)) %in% qc_setup_field_key(numeric_fields)])
  for(col in intersect(numeric_fields,names(d))) {
    was_numeric<-is.numeric(d[[col]])
    d[[col]]<-qc_numeric_input(d[[col]],col,"Setup numeric")
    if(!was_numeric)note(col,"converted numeric-looking field to numbers")
  }
  if(!is.null(source)) {
    if(!is.character(source) || length(source)!=1L || is.na(source))stop("source must be a column name or single panel label.",call.=FALSE)
    if(source %in% names(d)){columns$source<-source;note(source,"source column supplied")} else {
      d$source<-rep(source,nrow(d));columns$source<-"source";note("source","single panel label supplied")
    }
  } else if(is.null(columns$source) || !columns$source %in% names(d)) {
    d$source<-rep("unspecified",nrow(d));columns$source<-"source";note("source","guessed: source unavailable; unspecified group, check panel mapping")
  }
  if(is.null(columns$device) || !columns$device %in% names(d)) {
    if("MetaInfo_Operating System" %in% names(d)) {
      os<-tolower(as.character(d[["MetaInfo_Operating System"]]))
      device<-rep(NA_character_,nrow(d))
      device[!is.na(os) & grepl("windows|mac|linux|chrome",os)]<-"desktop"
      device[!is.na(os) & grepl("android|iphone|ios|ipod|mobile",os)]<-"mobile"
      device[!is.na(os) & grepl("ipad|tablet",os)]<-"tablet"
      d$device<-device;columns$device<-"device";note("device","guessed from operating system; check mobile/tablet/desktop classification")
    } else note("device","skipped: operating system and mapped device unavailable")
  }
  identifier_status<-qc_identifier_availability(qc_standardise(d,columns))
  if(identifier_status$ip)note(columns$ip_address,"IP matching disabled: dominant value treated as anonymised (>50% of observed rows)")
  if(identifier_status$fingerprint)note("device fingerprint","matching disabled: dominant fingerprint treated as anonymised (>50% of observed rows)")
  definition<-if(is.null(qsf))NULL else qc_setup_qsf(qsf,names(d))
  if(!is.null(definition))for(col in intersect(names(definition$missing_by_column),names(d))) {
    values<-definition$missing_by_column[[col]]
    labels_missing<-definition$missing_labels_by_column[[col]]
    x<-as.character(d[[col]])
    missing<-!is.na(x) & (suppressWarnings(as.numeric(x)) %in% values |
      qc_setup_label(x) %in% qc_setup_label(labels_missing))
    if(any(missing)){d[[col]][missing]<-NA;note(col,"recoded QSF missing-answer codes/labels to NA")}
  }
  inferred_grids<-list();inferred_text<-character();inferred_reversed<-list()
  if(!is.null(definition)) {
    inferred_grids<-definition$grids;inferred_text<-definition$open_text
    for(i in seq_len(nrow(definition$chosen)))note(definition$chosen$column[i],definition$chosen$reason[i])
    for(i in seq_len(nrow(definition$skipped)))note(definition$skipped$column[i],paste0("skipped: ",definition$skipped$reason[i]))
  } else {
    suffix<-"_(?:[0-9]+|Item[0-9]+(?:_[A-Za-z][A-Za-z0-9]*)?)$"
    candidates<-grep(suffix,names(d),value=TRUE,ignore.case=TRUE,perl=TRUE)
    candidates<-candidates[!grepl("^PAGE_(DISPLAY|SUBMIT)_[0-9]+$",candidates)]
    groups<-split(candidates,sub(suffix,"",candidates,ignore.case=TRUE,perl=TRUE))
    straightlining_only<-character()
    for(name in names(groups)) {
      if(grepl("quiz|check|test|attention",name,ignore.case=TRUE)) {
        note(name,"skipped guessed grid: quiz/check/test/attention stem");next
      }
      cols<-groups[[name]];values<-lapply(d[cols],function(x) {x<-as.character(unique(x));x<-x[!is.na(x)];x[nzchar(trimws(x))]})
      union_values<-unique(unlist(values,use.names=FALSE))
      substantive_values<-union_values[!qc_setup_qsf_missing(union_values)]
      numeric_scale<-suppressWarnings(as.numeric(substantive_values))
      slider<-length(cols)>=4L && length(numeric_scale)>0L && !anyNA(numeric_scale) &&
        all(is.finite(numeric_scale) & numeric_scale>=0 & numeric_scale<=100) && max(numeric_scale)>11 &&
        all(lengths(values)>=1L)
      if(slider) {
        why<-qc_setup_qsf_scale(union_values,paste(field_labels[cols],collapse=" "),character())
        if(!is.na(why) && startsWith(why,"excluded")) {
          note(name,paste0("skipped: ",why," (guessed from export labels)"));next
        }
        inferred_grids[[name]]<-cols;straightlining_only<-c(straightlining_only,name)
        note(name,"guessed 0-100 slider battery: straightlining only; patterning and other grid diagnostics excluded; check scale suitability")
        next
      }
      if(length(cols)>=3 && length(substantive_values)>=4 && length(substantive_values)<=11 &&
         all(lengths(values)>=1) && length(Reduce(intersect,values))>=1) {
        numeric_scale<-suppressWarnings(as.numeric(substantive_values))
        if(!anyNA(numeric_scale) && min(numeric_scale)==0) {
          observed<-suppressWarnings(as.numeric(unlist(lapply(d[cols],as.character),use.names=FALSE)))
          frequencies<-table(observed[is.finite(observed)])
          if(length(frequencies) && "0" %in% names(frequencies) && frequencies[["0"]]==max(frequencies)) {
            note(name,"skipped guessed grid: looks like counts; supply grids= if it is a scale")
            next
          }
        }
        text_labels<-field_labels[cols]
        why<-qc_setup_qsf_scale(union_values,paste(text_labels,collapse=" "),character())
        if(!is.na(why) && startsWith(why,"excluded")) {
          for(col in cols)note(col,paste0("skipped: ",why," (guessed from export labels)"))
          next
        }
        nonnumeric<-is.na(suppressWarnings(as.numeric(union_values)))
        if(any(nonnumeric & !qc_setup_label(union_values) %in% names(qc_setup_scale(union_values,labels)))) {
          for(col in cols)note(col,"skipped: guessed grid labels are not numeric or a known agreement scale; supply labels= or grids=")
          next
        }
        rev<-cols[grepl("\\(r\\)|reverse[ -]?(scored|coded)|\\[r\\]",tolower(text_labels),perl=TRUE)]
        if(length(rev))inferred_reversed[[name]]<-rev
        inferred_grids[[name]]<-cols;note(name,paste0("guessed grid: shared column stem and small common response set (",length(cols)," items); check frequency/change/satisfaction exclusions"))
      } else for(col in cols)note(col,"skipped: not a shared small-scale grid candidate")
    }
    if(length(straightlining_only))attr(inferred_grids,"straightlining_only")<-straightlining_only
    excluded<-unique(c(unlist(columns,use.names=FALSE),unlist(inferred_grids,use.names=FALSE),"PageLog"))
    for(col in setdiff(names(d),excluded)) {
      x<-d[[col]]
      if(!is.character(x) && !is.factor(x))next
      label<-paste(col,field_labels[col])
      if(qc_setup_field_key(col) %in% c("startdate","enddate","recordeddate","starttime","endtime",
         "useragent","pagelog","pagehistory","referer","pastedtext","headlessbrowser","timezone") ||
         grepl("_(clickTarget|clickTime|xPos|yPos|itemOrder|itemText)$",col)) {
        note(col,"skipped open text: session metadata/paradata");next
      }
      if(qc_setup_identifying(label)) {
        note(col,"skipped: possible contact or identifying field");next
      }
      # Work on distinct answers, then map back to every row (same result, much faster).
      distinct<-unique(x);position<-match(x,distinct);trimmed<-trimws(as.character(distinct))
      answered<-!is.na(trimmed[position]) & nzchar(trimmed[position])
      x<-trimmed[position][answered]
      if(qc_setup_mostly_numeric(x)){note(col,"skipped open text: at least 80% of answered values are numeric");next}
      words<-lengths(strsplit(trimmed,"[[:space:]]+"))[position][answered]
      if(length(x)>=3 && length(unique(tolower(x)))>=.3*length(x) && mean(words)>=3) {
        inferred_text<-c(inferred_text,col);note(col,"guessed open text: at least 30% distinct answers and mean at least 3 words")
      }
    }
  }
  minimum_text<-max(20L,ceiling(.01*nrow(d)))
  sparse_text<-inferred_text[vapply(inferred_text,function(col) {
    x<-as.character(d[[col]])
    sum(!is.na(x) & nzchar(trimws(x)))<minimum_text
  },FALSE)]
  for(col in sparse_text)note(col,paste0("skipped open text: fewer than ",minimum_text,
    " answered respondents (minimum 20 or 1% of rows, whichever is larger)"))
  inferred_text<-setdiff(inferred_text,sparse_text)
  if(!is.null(open_text))for(col in open_text)note(col,"explicit open-text override supplied by caller")
  if(!is.null(grids))for(name in names(grids))note(name,"explicit grid override supplied by caller")
  grids<-if(is.null(grids))inferred_grids else grids
  open_text<-if(is.null(open_text))inferred_text else open_text
  numeric_text<-open_text[vapply(open_text,function(col)col %in% names(d) && qc_setup_mostly_numeric(d[[col]]),FALSE)]
  for(col in numeric_text)note(col,"skipped open text: at least 80% of answered values are numeric")
  open_text<-setdiff(open_text,numeric_text)
  reversed<-if(is.null(reversed))if(is.null(definition))inferred_reversed else definition$reversed else reversed
  for(col in unique(unlist(grids,use.names=FALSE))) {
    if(!col %in% names(d))stop("Grid column missing: ",col,call.=FALSE)
    x<-as.character(d[[col]]);blank<-is.na(x) | !nzchar(trimws(x));x[blank]<-NA_character_
    num<-suppressWarnings(as.numeric(x))
    mapping<-if(!is.null(labels))qc_setup_scale(x,labels) else if(!is.null(definition))definition$mappings[[col]] else NULL
    if(is.null(mapping))mapping<-qc_setup_scale(x,labels)
    else mapping<-stats::setNames(unname(mapping),qc_setup_label(names(mapping)))
    nonnumeric<-!blank & is.na(num)
    hits<-match(qc_setup_label(x),names(mapping))
    if(any(nonnumeric & is.na(hits)))
      stop("Grid column '",col,"' has unmapped labels. Supply labels=c(label=value) to qc_setup(), or a raw QSF with recodes.",call.=FALSE)
    mapped<-nonnumeric | (!is.null(labels) & !blank & !is.na(hits))
    if(any(mapped)) {
      num[mapped]<-unname(mapping[hits[mapped]])
      note(col,if(!is.null(labels))"recoded using supplied labels" else if(is.null(definition))
        "recoded: guessed English agreement scale; check coding" else "recoded using QSF answer labels/recodes")
    }
    missing_values<-if(is.null(definition))numeric() else definition$missing_by_column[[col]]
    if(length(missing_values) && any(num %in% missing_values)) {
      num[num %in% missing_values]<-NA_real_;note(col,"recoded QSF missing-answer codes to NA")
    }
    d[[col]]<-num
  }
  # Missing numeric duration/Timing codes were replaced above; fail on other text.
  if(!is.null(columns$duration_seconds) && columns$duration_seconds %in% names(d))
    d[[columns$duration_seconds]]<-qc_numeric_input(d[[columns$duration_seconds]],columns$duration_seconds,"duration")
  if(is.null(page_times)) {
    if("PageLog" %in% names(d)){page_times<-qc_page_times_pagelog(d,columns);note("PageLog","page timings read from PageLog")}
    else if(qc_has_surveyengine_times(d)){page_times<-qc_page_times_surveyengine(d,columns$respondent_id);note("page_times","elapsed page timings read from SurveyEngine display/submit pairs")}
    else if(length(qc_timing_columns(names(d)))){page_times<-qc_page_times_qualtrics(d,columns);note("Page Submit","page timings read from Qualtrics Timing columns")}
    else note("page_times","skipped: no PageLog or Page Submit fields; reading-speed checks unavailable")
  }
  if(!is.null(page_times) && qc_has_surveyengine_times(page_times)) {
    timing_id<-if(columns$respondent_id %in% names(page_times))columns$respondent_id else if("respondent_id" %in% names(page_times))"respondent_id" else "RID"
    page_times<-qc_page_times_surveyengine(page_times,timing_id)
    if(unfinished_removed)page_times<-page_times[!page_times$respondent_id %in% as.character(excluded_rows[[columns$respondent_id]]),,drop=FALSE]
    note("page_times","wide SurveyEngine page_times converted to elapsed seconds")
  }
  if(!is.null(page_times))for(col in intersect(c("seconds","hidden_seconds","words"),names(page_times)))
    page_times[[col]]<-qc_numeric_input(page_times[[col]],col,"page timing")
  raw_qsf<-if(is.null(definition))NULL else definition$raw_qsf
  if(!is.null(raw_qsf) && !is.null(page_times) && !"words" %in% names(page_times))
    page_times$words<-qc_qsf_page_words(raw_qsf,page_times,qc_standardise(d,columns))
  local<-qc_setup_local_hours(d,columns,if(is.null(export_time_zone))imported$time_zone else export_time_zone,time_zone)
  d$local_start_hour<-local$hours;note(if(is.null(columns$start_time))"start_time" else columns$start_time,local$note)
  config<-list(responses=d,columns=columns,grids=grids,reversed=reversed,open_text=open_text,
               page_times=page_times,qsf=raw_qsf,proposal=notes,metadata_rows_removed=imported$metadata_rows,unfinished_rows_removed=unfinished_removed)
  class(config)<-"qc_config";print(config);invisible(config)
}

#' @rdname qc_setup
#' @param x An object returned by qc_setup().
#' @return The print method returns its input invisibly.
#' @export
print.qc_config <- function(x,...) {
  # Build every line first and print once: one cli call per proposal row was slow on wide surveys.
  grid_lines<-vapply(names(x$grids),function(name) {
    reasons<-x$proposal$reason[x$proposal$column==name]
    why<-if(length(reasons))utils::tail(reasons,1) else "explicit unnamed selection; check suitability"
    paste0("Grid \"",name,"\": ",length(x$grids[[name]])," items; ",why,".")
  },"")
  lines<-c(paste0("QC setup proposal: ",nrow(x$responses)," rows; check before running."),grid_lines,
    if(length(x$open_text))paste0("Open text: \"",x$open_text,"\"."),
    if(nrow(x$proposal))paste0(x$proposal$column,": ",x$proposal$reason),
    "CHECK: grid suitability, label order, missing codes, source/device, timing coverage and open-text privacy. Declare reversed items explicitly when unknown.")
  cli::cli_verbatim(lines)
  invisible(x)
}
