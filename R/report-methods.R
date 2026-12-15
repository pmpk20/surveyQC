qc_report_parameters <- function(arguments, flags) {
  functions<-list(timing=qc_timing,grids=qc_grids,text=qc_text,identity=qc_identity,
                  patterning=qc_patterning,decision=qc_decide,comparison=qc_compare)
  ignored<-c("responses","columns","page_times","grids","reversed","open_text","flags")
  values<-list();rows<-list()
  stringify<-function(x) {
    if(is.null(x))return("NULL")
    if(is.data.frame(x))return(paste0("supplied local table (",nrow(x)," rows)"))
    if(is.character(x))return(paste(if(!is.null(names(x)))paste0(names(x),"=",encodeString(x,quote='"')) else encodeString(x,quote='"'),collapse="; "))
    paste(format(x,trim=TRUE,digits=15),collapse="; ")
  }
  for(family in names(functions)) {
    fun<-functions[[family]];given<-arguments[[family]]
    parameters<-setdiff(names(formals(fun)),ignored)
    settings<-list()
    for(parameter in parameters) {
      value<-if(parameter %in% names(given))given[[parameter]] else if(parameter=="duplicate_respondent_strong" && family=="decision")
        isTRUE(attr(flags,"duplicate_respondent_strong")) else eval(formals(fun)[[parameter]],envir=environment(fun))
      settings[parameter]<-list(value)
      rows[[length(rows)+1L]]<-data.frame(family=family,parameter=parameter,value=stringify(value),
                                       numeric=is.numeric(value) || is.logical(value),stringsAsFactors=FALSE)
    }
    values[[family]]<-settings
  }
  rows[[length(rows)+1L]]<-data.frame(family="timing",parameter="33pct_median_fraction",value=format(1/3,digits=15),numeric=TRUE)
  rows[[length(rows)+1L]]<-data.frame(family="timing",parameter="48pct_median_fraction",value="0.48",numeric=TRUE)
  disabled<-isFALSE(arguments$comparison$enabled)
  values$comparison$enabled<-!disabled
  rows[[length(rows)+1L]]<-data.frame(family="comparison",parameter="enabled",value=as.character(!disabled),numeric=TRUE)
  list(values=values,register=do.call(rbind,rows))
}

qc_report_cutoffs <- function(flags, parameters, open_text) {
  t<-parameters$values$timing
  by<-intersect(t$by,names(flags))
  durations<-unique(as.data.frame(flags[c(by,"duration_group_median_seconds")]))
  durations$cutoff_33pct_seconds<-durations$duration_group_median_seconds/3
  durations$cutoff_48pct_seconds<-durations$duration_group_median_seconds*.48
  durations$custom_fraction_seconds<-if(is.null(t$custom_fraction))NA_real_ else durations$duration_group_median_seconds*t$custom_fraction
  durations$custom_minimum_seconds<-if(is.null(t$minimum_seconds))NA_real_ else t$minimum_seconds
  g<-parameters$values$grids;txt<-parameters$values$text
  percentile<-function(x,p)if(!length(x) || all(is.na(x)))NA_real_ else unname(stats::quantile(x,p,na.rm=TRUE))
  derived<-data.frame(family=c("grids","grids"),measure=c("grid_irv","longest_string"),
                      percentile=c(g$irv_percentile,g$longstring_percentile),
                      cutoff=c(percentile(flags$grid_irv,g$irv_percentile),percentile(flags$longest_string,g$longstring_percentile)))
  for(column in intersect(open_text,names(flags))) {
    x<-as.character(flags[[column]]);answered<-!is.na(x) & nzchar(trimws(x))
    derived<-rbind(derived,data.frame(family="text",measure=paste0(column," answer characters"),percentile=txt$length_percentile,
                                    cutoff=percentile(nchar(x[answered]),txt$length_percentile)))
  }
  list(duration=durations,sample=derived)
}

qc_report_checks <- function(flags, grids, reversed, open_text, parameters) {
  flag_names<-grep("^flag_",names(flags),value=TRUE)
  n<-nrow(flags)
  has<-function(cols) any(vapply(intersect(cols,names(flags)),function(nm)
    any(!is.na(flags[[nm]]) & nzchar(trimws(as.character(flags[[nm]])))),FALSE))
  grid_columns<-intersect(unlist(grids,use.names=FALSE),names(flags))
  straight_available<-any(vapply(grids,function(cols) {
    cols<-intersect(cols,names(flags))
    length(cols)>=2L && any(rowSums(!is.na(as.matrix(flags[cols])))>=2L)
  },FALSE))
  grids<-qc_non_slider_grids(grids)
  available<-vapply(flag_names,function(nm) {
    if(grepl("^flag_speeder",nm))return(any(is.finite(flags$duration_group_median_seconds)))
    if(nm=="flag_relative_speed")return(any(is.finite(flags$relative_speed_index)))
    if(nm=="flag_reading_speed")return(any(is.finite(flags$reading_words_per_minute)))
    if(nm=="flag_page_engagement")return(any(is.finite(flags$page_engagement_slope)))
    if(nm=="flag_fast_first_click")return("first_click_relative" %in% names(flags) && any(is.finite(flags$first_click_relative)))
    if(nm=="flag_mouse_sparse")return("mouse_relative_moves" %in% names(flags) && any(is.finite(flags$mouse_relative_moves)))
    if(nm=="flag_night_start")return(any(!is.na(if("local_start_hour" %in% names(flags))flags$local_start_hour else flags$start_hour)))
    if(nm=="flag_straightlining_slider")return(straight_available)
    if(nm=="flag_random_responding") {
      potential<-sum(vapply(names(grids),function(g) {
        cols<-intersect(grids[[g]],names(flags));rev<-intersect(reversed[[g]],cols)
        min(length(rev),length(setdiff(cols,rev)))
      },0L))
      return(length(grid_columns)>=2L && potential>=parameters$values$grids$inconsistent_pairs && any(is.finite(flags$grid_irv)))
    }
    if(nm=="flag_patterning")return(any(is.finite(flags$maximum_closed_agreement)))
    if(nm=="flag_straightlining")return(straight_available)
    if(nm=="flag_longstring")return(any(is.finite(flags$longest_string)))
    if(nm %in% c("flag_junk_text","flag_duplicate_text","flag_ai_style"))return(has(open_text))
    if(nm=="flag_recaptcha")return(has("Q_RecaptchaScore"))
    if(nm=="flag_relevant_id_duplicate")return(has(c("Q_RelevantIDDuplicate","Q_RelevantIDDuplicateScore")))
    if(nm=="flag_relevant_id_fraud")return(has("Q_RelevantIDFraudScore"))
    if(nm=="flag_duplicate_respondent")return(has("Q_DuplicateRespondent"))
    if(nm=="flag_ballot_box_stuffing")return(has("Q_BallotBoxStuffing"))
    if(nm=="flag_private_browser")return(has("Q_PrivateBrowserDetected"))
    if(nm=="flag_shared_ip")return(has("ip_address"))
    if(nm=="flag_same_device")return(has(c("ip_address","Q_DuplicateRespondent","Q_BallotBoxStuffing")))
    if(nm=="flag_device_cluster") {
      fields<-c("source","MetaInfo_Resolution","MetaInfo_Operating System","MetaInfo_Browser","MetaInfo_Version")
      if(!all(fields %in% names(flags)))return(FALSE)
      complete<-Reduce(`&`,lapply(flags[fields],function(x)!is.na(x) & nzchar(trimws(as.character(x)))))
      return(any(complete & !is.na(flags$start_hour)))
    }
    if(nm=="flag_outside_location")return(has("latitude") && has("longitude") && !is.null(parameters$values$identity$bounding_box))
    if(nm=="flag_hosting_ip")return(has("ip_address") && !is.null(parameters$values$identity$asn_table))
    TRUE
  },FALSE)
  for(name in flag_names[startsWith(flag_names,"flag_context_")]) {
    key<-switch(sub("flag_context_","",name),batch="comparison_batch_evaluated",duplicate="comparison_pair_evaluated",
      overlap="comparison_overlap_evaluated",overlap_phrase="comparison_overlap_evaluated",phrase="comparison_phrase_evaluated",wave="comparison_wave_evaluated")
    available[match(name,flag_names)]<-key %in% names(flags) && any(qc_as_flag(flags[[key]]))
    if(name=="flag_context_overlap_phrase")available[match(name,flag_names)]<-
      all(c("comparison_overlap_evaluated","comparison_phrase_evaluated") %in% names(flags)) &&
      any(qc_as_flag(flags$comparison_overlap_evaluated) & qc_as_flag(flags$comparison_phrase_evaluated))
    if(name=="flag_context_duplicate")available[match(name,flag_names)]<-available[match(name,flag_names)] &&
      "comparison_reference_cutoff" %in% names(flags) && any(is.finite(flags$comparison_reference_cutoff))
  }
  flagged<-vapply(flags[flag_names],function(x)sum(qc_as_flag(x)),0L)
  result<-data.frame(check=flag_names,input_available=unname(available | flagged>0L),n_flagged=flagged,
             denominator=rep(n,length(flag_names)),
             n_remove=vapply(flags[flag_names],function(x)sum(qc_as_flag(x) & flags$decision=="remove"),0L),
             n_review=vapply(flags[flag_names],function(x)sum(qc_as_flag(x) & flags$decision=="review"),0L),stringsAsFactors=FALSE)
  identifiers<-qc_identifier_availability(flags)
  if(identifiers$ip || identifiers$fingerprint) {
    result$reason<-""
    if(identifiers$ip) {
      at<-result$check=="flag_shared_ip"
      result$input_available[at]<-FALSE;result$reason[at]<-"IP matching disabled: dominant value treated as anonymised"
      at<-result$check=="flag_same_device"
      result$input_available[at]<-has(c("Q_DuplicateRespondent","Q_BallotBoxStuffing"))
      result$reason[at]<-"Anonymised IP excluded; independent platform fields remain eligible"
    }
    if(identifiers$fingerprint) {
      at<-result$check=="flag_device_cluster"
      result$input_available[at]<-FALSE;result$reason[at]<-"Fingerprint matching disabled: dominant value treated as anonymised"
    }
  }
  result
}

qc_report_methods <- function(state) {
  f<-state$flags;d<-state$parameters$values$decision
  counts<-vapply(c("keep","review","remove"),function(x)sum(f$decision==x),0L)
  checks<-state$checks$check[state$checks$input_available & !startsWith(state$checks$check,"flag_context_")]
  timing<-any(grepl("^flag_(speeder|relative_speed|reading_speed|page_engagement|mouse_sparse|fast_first_click|night_start)",checks))
  platform<-any(grepl("^flag_(recaptcha|relevant|duplicate_respondent|ballot|platform|private_browser|device_cluster|hosting_ip|same_device|ip|location|shared_ip|outside_location)",checks))
  content<-any(!grepl("^flag_(speeder|relative_speed|reading_speed|page_engagement|mouse_sparse|fast_first_click|night_start|recaptcha|relevant|duplicate_respondent|ballot|platform|private_browser|device_cluster|hosting_ip|same_device|ip|location|shared_ip|outside_location)",checks))
  families<-c("timing","content","platform/identity")[c(timing,content,platform)]
  citation<-utils::citation("surveyQC",auto=TRUE)
  citation_text<-paste(format(citation,style="text"),collapse=" ")
  weighted<-if(state$weighting$status=="unweighted")"The retained dataset was unweighted." else
    if(grepl("calibrat",state$weighting$description,ignore.case=TRUE))"Retained cases were weighted and calibrated to supplied margins." else
      "Retained cases received supplied or inverse-probability weights."
  paragraph<-paste0("Offline quality checks used surveyQC ",utils::packageVersion("surveyQC"),
    " (King, 2026). Of ",nrow(f)," input responses, ",counts["keep"]," were kept, ",counts["review"],
    " required review and ",counts["remove"]," were removed. Available checks covered ",
    if(length(families))paste(families,collapse=", ") else "no families with usable inputs",
    ". Removal required ",d$remove_families," evidence families or a strong platform flag with another effective signal; otherwise ",
    d$review_flags,if(d$review_flags==1)" within-family signal triggered review" else " within-family signals triggered review",
    ", subject to weak-signal safeguards. Review cases were ",
    if(state$review_action=="retain")"retained with unresolved flags" else "excluded from the retained dataset",
    ". ",weighted,if(isFALSE(state$parameters$values$comparison$enabled))" Comparative checks were disabled." else " Comparative context can trigger review, never removal.",
    " Settings are in threshold_register.csv; sample and duration cutoffs, per-flag counts and the software reference accompany it. Eligibility and completion were not independently assessed.")
  list(text=paragraph,citation=citation_text,bibtex=as.character(utils::toBibtex(citation)))
}
