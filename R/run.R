# Any flag value that is not clearly TRUE counts as FALSE (NA; text such as "1"/"yes" is read explicitly).
qc_as_flag <- function(x) {
  v <- if (is.character(x) || is.factor(x)) tolower(trimws(as.character(x))) %in% c("true", "t", "1", "yes") else as.logical(x)
  v[is.na(v)] <- FALSE
  v
}

#' Combine quality signals into decisions
#' @param flags Data frame of quality flags.
#' @param speeder_rule Speeder suffix: 48pct_median (default), 33pct_median, custom, or fastest_<p>pct matching the timing flag.
#' @param remove_families Minimum flagged families for removal.
#' @param review_flags Minimum substantive flags within a family for review (default 1 since v0.1.1). Weak night/AI flags cannot trigger review alone. Slider straightlining (flag_straightlining_slider) triggers review only and never counts towards removal.
#' @param duplicate_respondent_strong Whether Qualtrics duplicate-respondent is strong; defaults to the qc_identity attribute, otherwise FALSE.
#' @details A lone weak signal is ignored. Weak Platform/Identity evidence has three groups: same device (shared IP OR duplicate respondent OR ballot-box cookie), private browser, and device cluster. At least two different groups count as one platform signal. Underlying same-device reporting flags never count independently. Alongside a strong signal, weak groups count individually. The duplicate-respondent strong override upgrades the same-device group rather than counting it twice. When flag_same_device is absent, it is derived from the underlying columns.
#' @return Input with decision and reasons columns.
#' @examples
#' flags <- data.frame(flag_speeder_48pct_median = c(FALSE, TRUE))
#' qc_decide(flags)[c("decision", "reasons")]
#' @export
qc_decide <- function(flags, speeder_rule = "48pct_median", remove_families = 2, review_flags = 1, duplicate_respondent_strong = isTRUE(attr(flags,"duplicate_respondent_strong"))) {
  if (length(speeder_rule) != 1L || is.na(speeder_rule) ||
      !(speeder_rule %in% c("48pct_median", "33pct_median", "custom") ||
        grepl("^fastest_[0-9]+(\\.[0-9]+)?pct$", speeder_rule)))
    stop("speeder_rule must be 48pct_median, 33pct_median, custom or fastest_<p>pct.")
  if (startsWith(speeder_rule, "fastest_") &&
      !paste0("flag_speeder_", speeder_rule) %in% names(flags))
    stop("The selected fastest-percent flag is absent from flags.")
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
  families <- (t>0)+(c>0)+(p>0)
  fraud <- count(intersect(platform,strong_platform)) + strong_duplicate
  remove <- families >= remove_families | (fraud > 0 & (t+c+p >= 2))
  context_flag<-function(name)if(name %in% names(f))f[[name]] else rep(FALSE,nrow(flags))
  context_review<-context_flag("flag_context_batch") | context_flag("flag_context_duplicate") |
    context_flag("flag_context_wave") | context_flag("flag_context_overlap_phrase")
  # Guessed sliders left at one position may be untouched defaults: review only, never removal evidence.
  slider_review<-context_flag("flag_straightlining_slider")
  flags$decision <- ifelse(remove,"remove",ifelse(pmax(t,c,p)>=review_flags | context_review | slider_review,"review","keep"))
  flags$evidence_timing<-t>0;flags$evidence_content<-c>0;flags$evidence_platform<-p>0
  flags$evidence_family_count<-families
  context_names<-grep("^flag_context_",names(f),value=TRUE)
  flags$context_count<-count(context_names)
  flags$review_context<-context_review
  reasons <- rep("",nrow(flags))
  for(nm in names(f)) {
    on <- f[[nm]]
    reasons[on] <- paste0(reasons[on],ifelse(nzchar(reasons[on]),", ",""),nm)
  }
  flags$reasons <- reasons
  labels<-sub("^flag_","",names(f));labels<-gsub("_"," ",labels,fixed=TRUE)
  labels<-stats::setNames(labels,names(f))
  for(name in grep("^flag_speeder_",names(f),value=TRUE)) {
    label<-sub("^flag_speeder_","",name)
    label<-if(grepl("^[0-9]+pct_median$",label))paste0("duration < ",sub("pct_median$","",label),"% of group median") else
      if(startsWith(label,"fastest_"))paste0("fastest ",sub("pct$","%",sub("^fastest_","",label))," of duration group") else "custom duration threshold"
    labels[[name]]<-paste0(label,if(name!=selected)" (diagnostic; not selected)" else "")
  }
  context_labels<-c(flag_context_batch="unusual batch concentrations (review context)",
    flag_context_duplicate="unusually similar answers for a matched device/link peer",
    flag_context_overlap="overlapping elapsed sessions on a matched device/link (weak context)",
    flag_context_phrase="shared uncommon wording (not AI attribution)",
    flag_context_wave="declared cross-wave inconsistency or repeated prior link",
    flag_context_overlap_phrase="overlapping elapsed sessions AND uncommon wording shared by the same matched pair",
    flag_straightlining_slider="identical answers across guessed slider batteries (review only; may be untouched defaults)")
  labels[intersect(names(context_labels),names(labels))]<-context_labels[intersect(names(context_labels),names(labels))]
  descriptions<-rep("",nrow(flags))
  for(name in names(f)) {
    on<-f[[name]];descriptions[on]<-paste0(descriptions[on],ifelse(nzchar(descriptions[on]),"; ",""),labels[[name]])
  }
  flags$decision_explanation<-paste0(flags$decision,": ",families," substantive evidence families; ",
    flags$context_count," comparative flags. ",ifelse(flags$decision=="remove","Removal rule met. ",
      ifelse(context_review,"Comparative evidence warrants review only. ",ifelse(flags$decision=="keep","Review/removal rule not met. ","Standard review rule met. "))),
    ifelse(nzchar(descriptions),paste0("Observed flags: ",descriptions,". "),"No flags. "),
    "Selected speeder: ",speeder_rule,". Correlated/alternative flags are not independent votes; keep is not verification.")
  if("comparison_batch_metrics" %in% names(flags))flags$decision_explanation<-paste0(flags$decision_explanation,
    ifelse(nzchar(flags$comparison_batch_metrics),paste0(" Batch contrasts: ",flags$comparison_batch_metrics,"."),""))
  if("comparison_wave_fields" %in% names(flags))flags$decision_explanation<-paste0(flags$decision_explanation,
    ifelse(nzchar(flags$comparison_wave_fields),paste0(" Cross-wave fields: ",flags$comparison_wave_fields,"."),""))
  tibble::as_tibble(flags)
}

#' Summarise flags and decisions by fieldwork group
#' @param flags Response-level output from qc_run, or a data frame with decisions.
#' @param grids Named list of grid columns for variance checks.
#' @param variance_threshold Number of between-group standard deviations.
#' @return A tibble with group rates; variance checks are in its variance_check attribute.
#' @examples
#' flags <- data.frame(source = "example", device = "desktop",
#'                     decision = c("keep", "review"), flag_example = c(FALSE, TRUE))
#' qc_summary(flags)
#' @export
qc_summary <- function(flags, grids=list(), variance_threshold=2) {
  grids<-qc_non_slider_grids(grids)
  d <- flags
  if (!"start_time" %in% names(d)) d$start_time <- NA_character_
  d$day <- if (inherits(d$start_time, c("POSIXt", "Date"))) as.character(as.Date(d$start_time)) else as.character(tryCatch(as.Date(as.character(d$start_time), optional = TRUE), error = function(e) rep(as.Date(NA), nrow(d))))
  groups <- intersect(c("source","device","day"),names(d))
  keys <- if (nrow(d)) interaction(lapply(d[groups], function(x) ifelse(is.na(x),"(missing)",as.character(x))),drop=TRUE,lex.order=TRUE) else factor()
  flag_names <- grep("^flag_",names(d),value=TRUE)
  if(nrow(d)) {
    group <- as.integer(keys)
    first <- match(seq_len(nlevels(keys)),group)
    out <- tibble::as_tibble(d[first,groups,drop=FALSE])
    attr(out,"row.names") <- levels(keys)
    out$n <- tabulate(group,nbins=nlevels(keys))
    grouped_mean <- function(x) {
      present <- !is.na(x)
      x[!present] <- 0
      rowsum(x,group,reorder=TRUE) / rowsum(present*1,group,reorder=TRUE)
    }
    if(length(flag_names)) {
      rates <- grouped_mean(vapply(d[flag_names], function(x) as.numeric(qc_as_flag(x)), numeric(nrow(d))))
      for(j in seq_along(flag_names)) out[[flag_names[j]]] <- unname(rates[,j])
    }
    for(decision in c("keep","review","remove"))
      out[[paste0("rate_",decision)]] <- unname(grouped_mean(matrix(d$decision==decision,ncol=1))[,1])
  } else out <- tibble::tibble(n=integer())
  cols <- intersect(unlist(grids,use.names=FALSE),names(d))
  variance <- list()
  if(length(cols)) for (g in intersect(c("source","device"),names(d))) {
    lev <- unique(as.character(d[[g]])); lev <- lev[!is.na(lev)]
    s <- vapply(lev,function(l) stats::sd(as.numeric(as.matrix(d[which(d[[g]]==l),cols,drop=FALSE])),na.rm=TRUE),0)
    spread <- stats::sd(s,na.rm=TRUE)
    variance[[g]] <- tibble::tibble(group=g,level=lev,grid_standard_deviation=s,flag_variance=if(is.finite(spread)&&spread>0) abs(s-mean(s,na.rm=TRUE))>variance_threshold*spread else rep(FALSE,length(s)))
  }
  attr(out,"variance_check") <- if(length(variance)) do.call(rbind,variance) else tibble::tibble()
  if(nrow(d)) attr(out,"row.names") <- levels(keys)
  class(out) <- c("qc_summary",class(out)); out
}

#' @rdname qc_summary
#' @param x An object returned by qc_summary().
#' @param ... Additional printing arguments.
#' @return The print method returns its input invisibly.
#' @export
print.qc_summary <- function(x, ...) {
  cli::cli_text("Survey QC: {nrow(x)} fieldwork groups, {sum(x$n)} responses.")
  NextMethod("print")
}

#' Check a panel wave offline
#' @param responses Response data frame or qc_config from qc_setup().
#' @param columns Column map.
#' @param grids Named list of grid columns.
#' @param reversed Reversed items within each named grid.
#' @param open_text Open-text column names.
#' @param page_times Long page timing table.
#' @param qsf Optional QSF accepted by surveyBurden::parse_qsf; matches page question IDs.
#' @param comparison Named qc_compare() options, list() enables defaults; NULL disables comparative checks.
#' @param timing,grid_options,content,identity,patterning,decision Named argument lists for the corresponding check functions (content applies to qc_text).
#' @return List with flags/data (all annotated rows), summary and private comparisons.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2"),
#'                 duration_seconds = c(600, 660))
#' qc <- qc_run(d, columns = qc_columns(), comparison = NULL)
#' qc$flags[c("respondent_id", "decision")]
#' @export
qc_run <- function(responses, columns=qc_columns_qualtrics(), grids=list(), reversed=list(), open_text=character(), page_times=NULL, qsf=NULL, timing=list(), grid_options=list(), content=list(), identity=list(), patterning=list(), decision=list(), comparison=list()) {
  if(inherits(responses,"qc_config")) {
    cfg<-responses
    inherited<-qc_config_resolve(cfg,names(as.list(match.call())),
      list(columns=columns,grids=grids,reversed=reversed,open_text=open_text,page_times=page_times,qsf=qsf))
    columns<-inherited$columns;grids<-inherited$grids;reversed<-inherited$reversed
    open_text<-inherited$open_text;page_times<-inherited$page_times;qsf<-inherited$qsf
    responses<-cfg$responses
  }
  clash <- grep("^flag_|^decision$|^reasons$|^evidence_|^context_count$|^review_context$|^decision_explanation$|^comparison_", names(responses), value = TRUE)
  if (length(clash)) {
    names(responses)[match(clash, names(responses))] <- paste0("input_", clash)
    cli::cli_inform("Renamed {length(clash)} input column{?s} that would clash with surveyQC output: {.val {clash}} -> input_*.")
  }
  d <- qc_standardise(responses,columns)
  if(!is.null(qsf) && !is.null(page_times) && !"words" %in% names(page_times)) {
    page_times$words <- qc_qsf_page_words(qsf, page_times, d)
  }
  pieces <- list(do.call(qc_timing,c(list(responses=d,columns=qc_columns(),page_times=page_times),timing)), do.call(qc_grids,c(list(responses=d,grids=grids,reversed=reversed),grid_options)), do.call(qc_text,c(list(responses=d,open_text=open_text),content)),do.call(qc_identity,c(list(responses=d),identity)),do.call(qc_patterning,c(list(responses=d,grids=grids),patterning)))
  for(p in pieces) {
    fields <- setdiff(names(p),"respondent_id")
    d[fields] <- p[fields]
    setting <- attr(p,"duplicate_respondent_strong",exact=TRUE)
    if(!is.null(setting)) attr(d,"duplicate_respondent_strong") <- setting
  }
  compared<-if(is.null(comparison))NULL else do.call(qc_compare,c(list(responses=d,grids=grids,open_text=open_text),comparison))
  if(!is.null(compared)) {
    fields<-setdiff(names(compared$flags),"respondent_id");d[fields]<-compared$flags[fields]
  }
  d <- do.call(qc_decide,c(list(flags=d),decision))
  list(flags=d,data=d,summary=qc_summary(d,grids),comparisons=compared)
}
