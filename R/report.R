#' Produce a local QC dataset, disposition flow, methods and reconciled audit
#'
#' Calls [qc_run()] once, preserving its flags and decisions. Reports and private
#' respondent files stay in a caller-chosen local directory outside Git (a
#' cloud-synced folder is allowed). No service or API is contacted.
#' @param responses Data frame, local CSV/RDS/XLSX/XLS path, or qc_config from qc_setup().
#' @param output_dir Local output directory outside a Git tree (cloud-synced folders allowed).
#'   Existing report files are never overwritten.
#' @param columns Column map, as in [qc_run()].
#' @param grids,reversed,open_text Grid, reversed-item and text definitions passed to [qc_run()].
#' @param page_times Long timing table, NULL, the name of a PageLog column, or
#'   "qualtrics" to read Timing page-submit columns with the same column map.
#' @param qsf Optional local QSF path or parsed surveyBurden QSF object.
#' @param comparison Named qc_compare() options; NULL disables comparative checks.
#' @param timing,grid_options,content,identity,patterning,decision Named lists passed unchanged to [qc_run()].
#' @param weighting NULL for explicitly unweighted data. Otherwise a named list
#'   containing weights OR probability, optional trim for probabilities, and/or
#'   sample_margins plus population_margins for survey::rake. Values can be a
#'   numeric vector aligned to all input rows, a named numeric vector keyed by
#'   respondent IDs, a numeric column name, or an ID-keyed data frame with weight
#'   or response_probability. Weights are fitted/applied to retained cases only.
#' @param review_action "retain" (default) keeps review cases with their flags;
#'   "exclude" omits them from retained data without changing their QC decision.
#' @param format "auto", "qualtrics" or "generic" export import. Auto strips up to
#'   two Qualtrics metadata rows only when an ImportId row and ResponseId exist.
#' @param methods_citation Optional companion-note reference supplied by the caller.
#'   No DOI or publication status is invented if it is absent.
#' @return A qc_report object containing flags/annotated (all respondents), private
#'   comparisons, summary, cleaned retained data,
#'   full ledger, flow, audit_counts, audit_mapping, weighting diagnostics, methods,
#'   parameter/cutoff registers, layout metadata and named local file paths.
#' @details The audit uses anonymised source aliases S01 etc.; the local source
#'   key maps them to source names. Decision-family combinations are counted without collapsing categories.
#'   Every keep/review/remove row remains in the private ledger. Raw flags in a
#'   reason string can be inactive weak evidence; they are not independent votes.
#'   Input rows are scored as supplied: eligibility/completion are not inferred.
#'   The one-page audit uses at least 9 pt type and errors if an unusual number of
#'   sources/combinations cannot fit without truncation. Use attitude/agreement
#'   grids; frequency/change grids may be legitimately straightlined.
#'
#'   Supplied weights are preserved unless calibration is requested. Probability
#'   weights reuse [qc_weights()]. Margins alone calibrate equal base weights,
#'   explicitly labelled as such. Without weighting inputs, no weight column is
#'   fabricated and all outputs state unweighted. Choose output_dir with the data's
#'   privacy rules in mind: only the audit/flow PDFs and aggregate methods/citation
#'   are intended for public review; the remaining files can contain private data
#'   and belong wherever the respondent data themselves may be stored.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2"),
#'                 duration_seconds = c(600, 660))
#' out <- tempfile("survey-qc-", tmpdir = tempdir())
#' report <- qc_report(d, out, columns = qc_columns(), comparison = NULL)
#' report$weighting$status
#' @export
qc_report <- function(responses, output_dir, columns=qc_columns_qualtrics(),
                      grids=list(), reversed=list(), open_text=character(),
                      page_times=NULL, qsf=NULL, timing=list(), grid_options=list(),
                      content=list(), identity=list(), patterning=list(), decision=list(),
                      weighting=NULL, review_action=c("retain","exclude"),
                      format=c("auto","qualtrics","generic"), methods_citation=NULL, comparison=list()) {
  if(inherits(responses,"qc_config")) {
    cfg<-responses
    inherited<-qc_config_resolve(cfg,names(as.list(match.call())),
      list(columns=columns,grids=grids,reversed=reversed,open_text=open_text,page_times=page_times,qsf=qsf))
    columns<-inherited$columns;grids<-inherited$grids;reversed<-inherited$reversed
    open_text<-inherited$open_text;page_times<-inherited$page_times;qsf<-inherited$qsf
    responses<-cfg$responses
  }
  review_action<-match.arg(review_action);format<-match.arg(format)
  if(!is.null(methods_citation) && (!is.character(methods_citation) || length(methods_citation)!=1L ||
                                    is.na(methods_citation) || !nzchar(trimws(methods_citation))))
    stop("methods_citation must be a nonempty reference string or NULL.",call.=FALSE)
  destination<-qc_report_destination(output_dir)
  imported<-qc_report_read(responses,format)
  if(exists("cfg",inherits=FALSE))imported$metadata_rows<-cfg$metadata_rows_removed
  d<-imported$data
  if(!nrow(d))stop("A report requires at least one respondent row.",call.=FALSE)
  ids<-as.character(qc_standardise(d,columns)$respondent_id)
  if(anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids))
    stop("respondent_id must be present, nonempty and unique; check the column map.",call.=FALSE)
  if(is.character(qsf))qsf<-qc_report_local_path(qsf,"qsf")
  if(is.character(page_times)) {
    if(length(page_times)!=1L || is.na(page_times))stop("Invalid page_times specification.",call.=FALSE)
    page_times<-if(page_times=="qualtrics")qc_page_times_qualtrics(d,columns=columns) else if(page_times %in% names(d))
      qc_page_times_pagelog(d,columns=columns,log_column=page_times) else
        stop("page_times must name a present PageLog column or be 'qualtrics'.",call.=FALSE)
  }
  qc<-qc_run(d,columns=columns,grids=grids,reversed=reversed,open_text=open_text,page_times=page_times,qsf=qsf,
             timing=timing,grid_options=grid_options,content=content,identity=identity,patterning=patterning,decision=decision,comparison=comparison)
  flags<-qc$flags
  retain<-flags$decision=="keep" | (review_action=="retain" & flags$decision=="review")
  ledger<-qc_report_ledger(flags)
  weighted<-withCallingHandlers(qc_report_weighting(flags,retain,weighting),warning=function(w)
    stop("Weighting raised a warning; check the supplied probabilities/margins before reporting success.",call.=FALSE))
  cleaned<-weighted$data;weighted$data<-NULL
  parameters<-qc_report_parameters(list(timing=timing,grids=grid_options,text=content,identity=identity,
                                         patterning=patterning,decision=decision,comparison=if(is.null(comparison))list(enabled=FALSE) else comparison),flags)
  audit<-qc_report_audit(ledger,parameters$values$decision$speeder_rule,
    parameters$values$decision$duplicate_respondent_strong)
  cutoffs<-qc_report_cutoffs(flags,parameters,open_text)
  flow<-qc_report_flow(flags,retain)
  checks<-qc_report_checks(flags,grids,reversed,open_text,parameters)
  input_definitions<-list(unfinished_rows_removed=if(exists("cfg",inherits=FALSE))cfg$unfinished_rows_removed else 0L,columns=columns,grids=grids,straightlining_only=attr(grids,"straightlining_only"),reversed=reversed,open_text=open_text,
     page_times_supplied=!is.null(page_times),page_rows=if(is.null(page_times))0L else nrow(page_times),
     hidden_seconds_supplied=!is.null(page_times) && "hidden_seconds" %in% names(page_times),
     qsf_used_for_words=!is.null(qsf) && !is.null(page_times) && !"words" %in% names(page_times))
  state<-list(annotated=flags,comparisons=qc$comparisons,input_definitions=input_definitions,flags=flags,summary=qc$summary,cleaned=cleaned,ledger=ledger,retain=retain,flow=flow,
              source_key=flow[c("panel","source")],audit_counts=audit$counts,audit_mapping=audit$mapping,
              weighting=weighted,parameters=parameters,thresholds=parameters$register,
              sample_cutoffs=cutoffs$sample,duration_cutoffs=cutoffs$duration,checks=checks,
              review_action=review_action,metadata_rows_removed=imported$metadata_rows,methods_citation=methods_citation)
  methods<-qc_report_methods(state)
  state$methods<-methods$text;state$citation<-methods$citation
  file_names<-c(annotated="annotated_data.csv",pairs="PRIVATE_pairs.csv",batches="PRIVATE_batches.csv",
           phrases="PRIVATE_phrases.csv",waves="PRIVATE_wave_checks.csv",coverage="comparison_coverage.csv",reference="PRIVATE_pair_reference.csv",cleaned="retained_data.csv",ledger="PRIVATE_respondent_ledger.csv",audit="audit.pdf",flow="flow.pdf",
           methods="methods.txt",citation="citation.bib",thresholds="threshold_register.csv",sample_cutoffs="sample_cutoffs.csv",
           duration_cutoffs="duration_cutoffs.csv",checks="check_availability.csv",flow_counts="source_flow.csv",
           source_key="PRIVATE_source_key.csv",audit_counts="PRIVATE_audit_counts.csv",audit_mapping="PRIVATE_audit_mapping.csv",
           weighting="weighting.txt",inputs="input_definitions.txt",manifest="manifest.txt")
  if(file.exists(destination) && !dir.exists(destination))stop("output_dir is not a directory.",call.=FALSE)
  if(!dir.exists(destination) && !dir.create(destination,recursive=TRUE,showWarnings=FALSE))stop("Could not create output_dir.",call.=FALSE)
  destination<-normalizePath(destination,winslash="/",mustWork=TRUE)
  final<-file.path(destination,file_names);names(final)<-names(file_names)
  if(any(file.exists(final)))stop("Report files already exist; choose a fresh output directory. No files were overwritten.",call.=FALSE)
  stage<-tempfile(".surveyQC-",tmpdir=destination)
  if(!dir.create(stage))stop("Could not create report staging directory.",call.=FALSE)
  on.exit({
    normal<-normalizePath(stage,winslash="/",mustWork=FALSE)
    if(startsWith(normal,paste0(destination,"/")))unlink(stage,recursive=TRUE)
  },add=TRUE)
  files<-file.path(stage,file_names);names(files)<-names(file_names)
  audit_layout<-qc_report_draw_audit(state,files[["audit"]])
  flow_layout<-qc_report_draw_flow(state,files[["flow"]])
  write_csv<-function(x,name)qc_report_write_csv(x,files[[name]])
  write_csv(flags,"annotated");write_csv(cleaned,"cleaned");write_csv(ledger,"ledger")
  for(name in c("pairs","batches","phrases","waves","coverage"))
    write_csv(if(is.null(qc$comparisons))data.frame(status="disabled") else qc$comparisons[[name]],name)
  write_csv(if(is.null(qc$comparisons))data.frame(status="disabled") else qc$comparisons$null_reference,"reference")
  write_csv(state$thresholds,"thresholds");write_csv(state$sample_cutoffs,"sample_cutoffs")
  write_csv(state$duration_cutoffs,"duration_cutoffs");write_csv(checks,"checks")
  write_csv(flow,"flow_counts");write_csv(state$source_key,"source_key")
  write_csv(state$audit_counts,"audit_counts");write_csv(state$audit_mapping,"audit_mapping")
  writeLines(enc2utf8(state$methods),files[["methods"]],useBytes=TRUE)
  writeLines(enc2utf8(methods$bibtex),files[["citation"]],useBytes=TRUE)
  weighting_text<-c(paste0("Status: ",weighted$status),weighted$description,
                     paste0("Kish design effect: ",weighted$kish_design_effect),
                     paste0("Effective sample size: ",weighted$effective_sample_size))
  if(!is.null(weighting))weighting_text<-c(weighting_text,"Local supplied weighting specification:",
    utils::capture.output(dput(weighting)))
  writeLines(enc2utf8(weighting_text),files[["weighting"]],useBytes=TRUE)
  writeLines(enc2utf8(utils::capture.output(dput(input_definitions))),files[["inputs"]],useBytes=TRUE)
  manifest<-c(paste0("surveyQC ",utils::packageVersion("surveyQC")),paste0("Input respondent rows: ",nrow(flags)),
              paste0("Qualtrics metadata rows removed: ",imported$metadata_rows),
              paste0("Explicitly unfinished rows excluded during setup: ",input_definitions$unfinished_rows_removed),
              paste0("Weighting: ",weighted$status),paste0("Review policy: ",review_action),
              "Public-safe aggregate PDFs: audit.pdf, flow.pdf (source aliases only).",
              "Aggregate methods/citation: methods.txt, citation.bib. Review supplied citation before publication.",
              "PRIVATE: annotated_data.csv contains ALL respondents, decisions, explanations and flags. Comparative tables are private, never fraud labels.",
              "PRIVATE: retained_data.csv contains respondent data; the all-respondent ledger includes identifiers and flags.",
              "All other CSV/settings files are local working records; do not upload them without owner review.",
              "Audit rows: effective Timing, Content and Platform/Identity combinations; no collapsing.",
              "No eligibility/completion claims or ground-truth fraud labels are inferred.",unname(file_names))
  writeLines(manifest,files[["manifest"]],useBytes=TRUE)
  copied<-file.copy(files,final,overwrite=FALSE)
  if(!all(copied))stop("Could not publish every report artifact; no pre-existing file was overwritten.",call.=FALSE)
  state$files<-final;state$layout<-list(audit=audit_layout,flow=flow_layout)
  state$version<-as.character(utils::packageVersion("surveyQC"))
  class(state)<-"qc_report"
  print(state)
  invisible(state)
}

#' @rdname qc_report
#' @param x An object returned by qc_report().
#' @param ... Additional printing arguments.
#' @return The print method returns its input invisibly.
#' @export
print.qc_report <- function(x,...) {
  cli::cli_text("surveyQC report: {nrow(x$flags)} input, {nrow(x$cleaned)} retained; {x$weighting$status}.")
  cli::cli_text("Audit and flow PDFs plus private data/ledger files written locally. Review cases: {sum(x$flags$decision=='review')}.")
  invisible(x)
}
