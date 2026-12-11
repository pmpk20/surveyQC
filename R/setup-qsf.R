# QSF-only setup metadata; never reads responses or contacts Qualtrics.
qc_setup_qsf_label <- function(x) {
  original<-as.character(x);u<-unique(original)
  x<-gsub("<[^>]*>"," ",u)
  x<-gsub("&nbsp;|&#160;"," ",x,ignore.case=TRUE)
  x<-gsub("&amp;","and",x,ignore.case=TRUE)
  x<-gsub("&rsquo;|&lsquo;|&#39;|&apos;","'",x,ignore.case=TRUE)
  x<-tolower(x)
  x<-gsub("[^[:alnum:]]+"," ",x)
  cleaned<-trimws(gsub("[[:space:]]+"," ",x))
  cleaned[match(original,u)]
}

qc_setup_qsf_missing <- function(x) {
  grepl("prefer not|rather not|do not know|don t know|dont know|not sure|not applicable|not relevant|no opinion|unable to answer|cannot answer",qc_setup_qsf_label(x))
}

# Shared exclusions for both metadata and generic text proposals.
qc_setup_identifying <- function(x) {
  grepl("\\b(email|e mail|name|postcode|post code|postal|zip|phone|telephone|contact|registration|vrn|plate|address)\\b",qc_setup_qsf_label(x),perl=TRUE)
}

qc_setup_text_reason <- function(p, tag) {
  stem<-if(is.null(p$QuestionText))"" else paste(p$QuestionText,collapse=" ")
  label<-qc_setup_qsf_label(paste(tag,stem))
  selector<-if(is.null(p$Selector))"" else as.character(p$Selector)[1]
  if(qc_setup_identifying(paste(tag,stem)))return("excluded possible identifying/contact field")
  if(selector=="FORM")return("excluded TE FORM: structured/number-entry boxes")
  settings<-p$Validation$Settings
  types<-unlist(settings[intersect(c("Type","ContentType","ContentTypeFormat","ValidationType"),names(settings))],use.names=FALSE)
  if(any(!tolower(as.character(types)) %in% c("","none","off","false","0")))
    return("excluded content-validated text entry")
  if(isTRUE(p$DataVisibility$Hidden) || identical(p$Displayed,FALSE) || isTRUE(p$IsHidden) ||
     grepl("display[[:space:]]*:[[:space:]]*none|visibility[[:space:]]*:[[:space:]]*hidden",stem,ignore.case=TRUE))
    return("excluded never-displayed/hidden question")
  visible<-gsub("(?is)<(script|style)[^>]*>.*?</\\1>","",stem,perl=TRUE)
  visible<-trimws(gsub("<[^>]*>","",visible))
  if(!nzchar(visible) || (grepl("<(script|style)\\b",stem,ignore.case=TRUE) && nchar(visible)<nchar(stem)*.5) ||
     grepl("function[[:space:]]*\\(|document[.]|Qualtrics[.]|var[[:space:]]+[[:alnum:]_]+[[:space:]]*=",visible))
    return("excluded predominantly HTML/CSS/JavaScript question")
  if(grepl("selected.*other|other.*(specify|describe)|please specify",label))
    return("excluded Other/please specify text entry")
  if(selector %in% c("ESTB","ML"))return(NA_character_)
  if(selector=="SL" && grepl("\\b(why|reason|comment|explain|explanation)\\b",qc_setup_qsf_label(stem),perl=TRUE))return(NA_character_)
  "excluded text entry: not an essay or request for a reason/comment/explanation"
}

qc_setup_qsf_scale <- function(answer_labels, stem, row_labels) {
  a<-qc_setup_qsf_label(answer_labels)
  a<-a[nzchar(a) & !qc_setup_qsf_missing(a)]
  stem<-paste(qc_setup_qsf_label(stem),collapse=" ")
  rows<-paste(qc_setup_qsf_label(row_labels),collapse=" ")
  if(grepl("how often|frequency|times per|days per|how many times",stem) ||
     any(grepl("^(never|rarely|sometimes|often|always|daily|weekly|monthly|yearly|every day|every week|every month|once a|twice a|[0-9]+ times)",a)))
    return("excluded frequency scale; identical answers may be genuine")
  if(grepl("change since|changed since|compared (to|with)|more or less likely|change in",stem) ||
     any(grepl("^(much |a lot |slightly |somewhat )?(more|less|better|worse)|^no change$|^the same$",a)))
    return("excluded change/comparison scale; identical answers may be genuine")
  if(any(grepl("\\b(unlikely|likely)\\b",a,perl=TRUE)) ||
     grepl("\\b(intend|intention|intentions|plan to)\\b",stem,perl=TRUE))
    return("excluded likelihood/intention scale; identical answers may be genuine")
  mode<-grepl("\\b(bus|train|tram|car|cycling|bicycle|walking|walk|taxi|transport|travel mode|ferry|scooter|motorcycle)\\b",paste(stem,rows),perl=TRUE)
  if(mode && (grepl("satisf",stem) || any(grepl("satisf",a))))
    return("excluded satisfaction-with-mode scale; identical answers may be genuine")
  if(length(a)>=2 && any(grepl("disagree",a)) && any(grepl("agree",a) & !grepl("disagree",a)))return(NA_character_)
  # Other bipolar attitudes, but not numerical frequencies or mode satisfaction.
  pairs<-list(c("unimportant","important"),c("unfavourable|unfavorable","favourable|favorable"),
              c("negative","positive"),c("bad|poor","good|excellent"),c("unacceptable","acceptable"),
              c("oppose","support"))
  for(pair in pairs)if(length(a)>=2 && any(grepl(paste0("\\b(",pair[1],")\\b"),a,perl=TRUE)) &&
     any(grepl(paste0("\\b(",pair[2],")\\b"),a,perl=TRUE)))return(NA_character_)
  "skipped: answer labels do not identify an agreement/attitude scale"
}

qc_setup_qsf <- function(qsf, data_names) {
  result<-list(grids=list(),open_text=character(),mappings=list(),reversed=list(),
    skipped=data.frame(column=character(),reason=character(),stringsAsFactors=FALSE),
    chosen=data.frame(column=character(),reason=character(),stringsAsFactors=FALSE),
    missing_by_column=list(),missing_labels_by_column=list(),raw_qsf=NULL)
  note<-function(column,reason,chosen=FALSE) {
    field<-if(chosen)"chosen" else "skipped"
    result[[field]]<<-rbind(result[[field]],data.frame(column=column,reason=reason,stringsAsFactors=FALSE))
  }
  if(is.null(qsf))return(result)
  if(is.character(qsf)) {
    qsf<-qc_report_local_path(qsf,"qsf")
    if(length(qsf)!=1L || !file.exists(qsf) || dir.exists(qsf))stop("qsf must be a readable local QSF path.",call.=FALSE)
    if(!requireNamespace("surveyBurden",quietly=TRUE))stop("Install surveyBurden to read QSF paths, or supply a parsed QSF object.",call.=FALSE)
    qsf<-surveyBurden::read_qsf(qsf)
  }
  if(is.data.frame(qsf)) {
    # parse_qsf() catalogues are lossy: no export tags, row IDs or exact recodes.
    required<-c("question_id","std_type","label_text","question_text")
    if(!all(required %in% names(qsf)))stop("Parsed QSF needs question_id, std_type, label_text and question_text.",call.=FALSE)
    for(i in seq_len(nrow(qsf))) {
      id<-as.character(qsf$question_id[i]);kind<-as.character(qsf$std_type[i])
      candidates<-data_names[startsWith(data_names,paste0(id,"_"))]
      if(kind=="matrix") {
        labels<-strsplit(ifelse(is.na(qsf$label_text[i]),"",qsf$label_text[i])," | ",fixed=TRUE)[[1]]
        reason<-qc_setup_qsf_scale(labels,qsf$question_text[i],character())
        if(!is.na(reason))note(id,reason) else if(length(candidates)>=2) {
          result$grids[[id]]<-candidates
          note(id,"QSF catalogue agreement/attitude grid; export columns guessed by question ID; check against raw QSF",TRUE)
          note(id,"parsed QSF omits exact recodes and row polarity; common labels require setup mapping; use raw QSF for exact recodes")
        } else note(id,"parsed QSF has no matching grid columns; export tags are unavailable")
      } else if(kind=="open_text") {
        selector<-if("selector" %in% names(qsf))as.character(qsf$selector[i]) else ""
        reason<-qc_setup_text_reason(list(QuestionText=qsf$question_text[i],Selector=selector),id)
        if(!is.na(reason))note(id,reason) else {
          cols<-intersect(c(id,candidates),data_names)
          if(length(cols)) {result$open_text<-union(result$open_text,cols);note(id,"QSF catalogue essay/reason text; column matching guessed; verify validation/visibility in raw QSF",TRUE)} else note(id,"no matching response column")
        }
      }
    }
    return(result)
  }
  if(!is.list(qsf) || is.null(qsf$SurveyElements))stop("qsf must be a local QSF path, qsf_raw or surveyBurden::parse_qsf catalogue.",call.=FALSE)
  if(!inherits(qsf,"qsf_raw"))class(qsf)<-unique(c("qsf_raw",class(qsf)))
  result$raw_qsf<-qsf
  elements<-Filter(function(x)identical(x$Element,"SQ"),qsf$SurveyElements)
  scalar<-function(x,otherwise="")if(length(x) && !is.na(x[1]))as.character(x[1]) else otherwise
  # Block membership and nested survey flow, including branches/randomisers.
  blocks<-list();flow_ids<-character()
  collect_blocks<-function(x) {
    if(!is.list(x))return(invisible(NULL))
    if(!is.null(x$BlockElements) && !is.null(x$ID)) {
      blocks[[scalar(x$ID)]]<<-x;return(invisible(NULL))
    }
    for(child in x)if(is.list(child))collect_blocks(child)
  }
  collect_flow<-function(x) {
    if(!is.list(x))return(invisible(NULL))
    if(!is.null(x$ID) && scalar(x$ID) %in% names(blocks))flow_ids<<-c(flow_ids,scalar(x$ID))
    for(child in x)if(is.list(child))collect_flow(child)
  }
  for(e in qsf$SurveyElements)if(identical(e$Element,"BL"))collect_blocks(e$Payload)
  for(e in qsf$SurveyElements)if(identical(e$Element,"FL"))collect_flow(e$Payload)
  live_ids<-character()
  for(block_id in unique(flow_ids)) {
    block<-blocks[[block_id]]
    if(tolower(scalar(block$Type))=="trash")next
    for(row in block$BlockElements)if(is.list(row) && scalar(row$Type)=="Question")
      live_ids<-c(live_ids,scalar(row$QuestionID))
  }
  ids<-vapply(elements,function(e)scalar(e$Payload$QuestionID,scalar(e$PrimaryAttribute)),"")
  tags<-vapply(seq_along(elements),function(i)scalar(elements[[i]]$Payload$DataExportTag,ids[i]),"")
  duplicated_tags<-unique(tags[duplicated(tags)])
  for(i in which(!ids %in% live_ids))note(tags[i],paste0("ignored QSF question ",ids[i],": Trash or not in survey flow"))
  live<-which(ids %in% live_ids);live<-live[order(match(ids[live],live_ids))]
  for(tag in intersect(duplicated_tags,tags[live])) {
    chosen<-live[match(tag,tags[live])]
    note(tag,paste0("duplicated export tag: selected live survey-flow question ",ids[chosen],"; ignored other copies"),TRUE)
  }
  elements<-elements[live[!duplicated(tags[live])]]
  for(element in elements) {
    p<-element$Payload
    scalar<-function(x,otherwise="")if(length(x) && !is.na(x[1]))as.character(x[1]) else otherwise
    id<-scalar(p$QuestionID,scalar(element$PrimaryAttribute));tag<-scalar(p$DataExportTag,id)
    qt<-scalar(p$QuestionType);stem<-scalar(p$QuestionText)
    # Missing-response options belong to their question even when its scale is
    # deliberately excluded from straightlining. Do not recode other answers.
    if(qt %in% c("Matrix","MC")) {
      options<-if(qt=="Matrix")p$Answers else p$Choices
      option_labels<-qc_qsf_labels(options)
      option_ids<-names(options)
      if(is.null(option_ids))option_ids<-as.character(seq_along(options))
      option_codes<-suppressWarnings(as.numeric(option_ids))
      if(anyNA(option_codes))option_codes<-seq_along(options)
      if(length(p$RecodeValues)) {
        supplied<-unlist(p$RecodeValues,use.names=TRUE)
        at<-match(option_ids,names(supplied));use<-!is.na(at)
        option_codes[use]<-suppressWarnings(as.numeric(supplied[at[use]]))
      }
      if(qt=="Matrix") {
        row_ids<-names(p$Choices)
        if(is.null(row_ids))row_ids<-as.character(seq_along(p$Choices))
        display_order<-as.character(unlist(p$ChoiceOrder,use.names=FALSE))
        if(length(display_order) && !anyDuplicated(display_order) && all(display_order %in% row_ids))row_ids<-display_order
        row_columns<-vapply(row_ids,function(rowid) {
          export_tag<-if(is.list(p$ChoiceDataExportTags) && !is.null(p$ChoiceDataExportTags[[rowid]]))scalar(p$ChoiceDataExportTags[[rowid]]) else ""
          found<-intersect(c(export_tag,paste0(tag,"_",rowid),paste0(id,"_",rowid)),data_names)
          if(length(found))found[1] else ""
        },"")
        positional<-paste0(tag,"_",seq_along(row_ids))
        if(any(!nzchar(row_columns)) && all(positional %in% data_names)) {
          row_columns<-positional
          note(tag,"QSF matrix columns mapped by display position; choice-ID columns incomplete",TRUE)
        }
        names(row_columns)<-row_ids
        response_cols<-unique(unname(row_columns[nzchar(row_columns)]))
      } else {
        response_cols<-intersect(unique(c(tag,id)),data_names)
        # Multiple-response exports can have one response column per choice.
        if(!length(response_cols))response_cols<-intersect(
          c(paste0(tag,"_",option_ids),paste0(id,"_",option_ids)),data_names)
      }
      missing<-qc_setup_qsf_missing(option_labels)
      for(col in response_cols) {
        result$missing_by_column[[col]]<-unique(option_codes[missing & !is.na(option_codes)])
        result$missing_labels_by_column[[col]]<-unique(option_labels[missing])
      }
    }
    if(qt=="Matrix") {
      if(!identical(scalar(p$Selector),"Likert") || identical(scalar(p$SubSelector),"MultipleAnswer")) {note(tag,"skipped non-Likert or multiple-answer matrix");next}
      answers<-qc_qsf_labels(p$Answers);rows<-qc_qsf_labels(p$Choices)
      reason<-qc_setup_qsf_scale(answers,stem,rows)
      if(!is.na(reason)) {note(tag,reason);next}
      ids<-row_ids;rows<-qc_qsf_labels(p$Choices)[match(ids,if(is.null(names(p$Choices)))as.character(seq_along(p$Choices)) else names(p$Choices))]
      cols<-character();rev<-character()
      for(j in seq_along(ids)) {
        found<-unname(row_columns[j])
        if(nzchar(found)) {
          cols<-c(cols,found)
          if(grepl("\\(r\\)|reverse[ -]?(scored|coded)|\\[r\\]",tolower(rows[j]),perl=TRUE))rev<-c(rev,found)
        } else note(paste0(tag,"_",ids[j]),"QSF grid item has no matching response column")
      }
      if(length(cols)<2) {note(tag,"QSF grid has fewer than two matching response columns");next}
      result$grids[[tag]]<-cols
      if(length(rev))result$reversed[[tag]]<-rev
      answer_ids<-names(p$Answers);if(is.null(answer_ids))answer_ids<-as.character(seq_along(answers))
      recodes<-suppressWarnings(as.numeric(answer_ids))
      if(anyNA(recodes))recodes<-seq_along(answers)
      names(recodes)<-answer_ids
      if(length(p$RecodeValues)) {
        supplied<-unlist(p$RecodeValues,use.names=TRUE)
        at<-match(answer_ids,names(supplied));use<-!is.na(at)
        values<-suppressWarnings(as.numeric(supplied[at[use]]))
        if(anyNA(values))stop("QSF has nonnumeric answer recodes for grid ",tag,"; supply a numeric labels mapping.",call.=FALSE)
        recodes[use]<-values
      }
      missing<-qc_setup_qsf_missing(answers)
      mapping<-unname(recodes);mapping[missing]<-NA_real_;names(mapping)<-answers
      for(col in cols) {
        result$mappings[[col]]<-mapping
        result$missing_by_column[[col]]<-unique(unname(recodes[missing]))
      }
      note(tag,"QSF Matrix/Likert agreement or attitude scale; verify item polarity",TRUE)
    } else if(qt=="TE") {
      reason<-qc_setup_text_reason(p,tag)
      if(!is.na(reason)){note(tag,reason);next}
      cols<-intersect(unique(c(tag,id)),data_names)
      if(!length(cols))cols<-data_names[startsWith(data_names,paste0(tag,"_"))]
      if(length(cols)) {result$open_text<-union(result$open_text,cols);note(tag,"QSF essay or request for a reason/comment/explanation",TRUE)} else note(tag,"QSF text-entry question has no matching response column")
    }
  }
  result
}
