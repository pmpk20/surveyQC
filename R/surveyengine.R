#' Convert SurveyEngine display/submit timestamps to page times
#'
#' @param timestamps Data frame containing paired PAGE_DISPLAY_n and PAGE_SUBMIT_n
#'   columns, measured in seconds since the session began. Numeric strings work.
#' @param id Respondent identifier column, default RID.
#' @return A tibble with respondent_id, page and seconds. Pages empty for every
#'   respondent are omitted; incomplete pairs within a page retain missing seconds.
#'   Negative or nonfinite elapsed times become missing, with a message; unpaired
#'   columns are errors. These
#'   elapsed times do not measure whether the browser tab was visible.
#' @examples
#' d <- data.frame(RID = c("001", "002"), PAGE_DISPLAY_1 = c(0, 0),
#'                 PAGE_SUBMIT_1 = c(20, 30))
#' qc_page_times_surveyengine(d)
#' @export
qc_page_times_surveyengine <- function(timestamps, id="RID") {
  if(!is.data.frame(timestamps) || length(id)!=1L || is.na(id) || !id %in% names(timestamps))
    stop("timestamps must be a data frame containing the id column.",call.=FALSE)
  ids<-as.character(timestamps[[id]])
  if(anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids))
    stop("SurveyEngine timestamps require unique, nonmissing respondent IDs.",call.=FALSE)
  fields<-grep("^PAGE_(DISPLAY|SUBMIT)_[0-9]+$",names(timestamps),value=TRUE)
  pages<-unique(sub("^PAGE_(DISPLAY|SUBMIT)_","",fields))
  pages<-pages[order(as.numeric(pages))]
  out<-list()
  for(page in pages) {
    cols<-paste0(c("PAGE_DISPLAY_","PAGE_SUBMIT_"),page)
    if(!all(cols %in% fields))stop("Missing SurveyEngine timing column: ",paste(setdiff(cols,fields),collapse=", "),call.=FALSE)
    display<-qc_numeric_input(timestamps[[cols[1]]],cols[1],"SurveyEngine timing")
    submit<-qc_numeric_input(timestamps[[cols[2]]],cols[2],"SurveyEngine timing")
    if(all(is.na(display) & is.na(submit)))next
    seconds<-submit-display
    bad<-(!is.na(display) & (!is.finite(display) | display<0)) | (!is.na(submit) & (!is.finite(submit) | submit<0)) |
      (!is.na(seconds) & (!is.finite(seconds) | seconds<0))
    if(any(bad)) {
      seconds[bad]<-NA_real_
      message("SurveyEngine timing ",paste(cols,collapse=" / "),": ",sum(bad)," invalid pair(s) (negative or submit before display) set to missing.")
    }
    out[[length(out)+1L]]<-tibble::tibble(respondent_id=ids,page=paste0("PAGE_",page),seconds=seconds)
  }
  if(!length(out))return(tibble::tibble(respondent_id=character(),page=character(),seconds=numeric()))
  tibble::as_tibble(do.call(rbind,out))
}

qc_has_surveyengine_times <- function(d)any(grepl("^PAGE_(DISPLAY|SUBMIT)_[0-9]+$",names(d)))
