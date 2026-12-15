proof_flag <- function(x) {
  v<-if(is.character(x) || is.factor(x))tolower(trimws(as.character(x))) %in% c("true","t","1","yes") else as.logical(x)
  v[is.na(v)]<-FALSE;v
}

proof_families <- function(flags, speeder_rule="48pct_median", duplicate_respondent_strong=FALSE) {
  f <- flags[grep("^flag_", names(flags))]
  # Any flag value that is not clearly TRUE counts as FALSE (NA, or text such as "1"/"yes" handled explicitly).
  f[] <- lapply(f, proof_flag)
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
  content <- content[!grepl("^flag_straightlined_|^flag_context_", content)]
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

proof_audit_counts <- function(ledger, speeder_rule="48pct_median", duplicate_respondent_strong=FALSE) {
  required<-c("respondent_id","source","decision","reasons")
  if(!all(required %in% names(ledger)) || anyNA(ledger$respondent_id) || anyDuplicated(ledger$respondent_id) ||
     anyNA(ledger$decision) || !all(ledger$decision %in% c("keep","review","remove")))stop("Invalid ledger.")
  chosen<-ledger$decision %in% c("remove","review")
  if(!any(chosen))return(data.frame(source=character(),decision=character(),combination=character(),n=integer()))
  f<-proof_families(ledger,speeder_rule,duplicate_respondent_strong)
  labels<-vapply(which(chosen),function(i)paste(names(f)[unlist(f[i,])],collapse=" + "),"")
  labels<-gsub("Platform","Platform/Identity",labels,fixed=TRUE)
  labels[!nzchar(labels)]<-"Context only"
  source<-as.character(ledger$source);source[is.na(source)]<-"(missing)"
  aggregate(list(n=rep(1L,sum(chosen))),list(source=source[chosen],decision=ledger$decision[chosen],combination=labels),sum)
}

proof_audit_reconciles <- function(ledger, page_counts, speeder_rule="48pct_median", duplicate_respondent_strong=FALSE) {
  expected <- proof_audit_counts(ledger,speeder_rule,duplicate_respondent_strong)
  required <- c("source","decision","combination","n")
  if (!is.data.frame(page_counts) || !identical(names(page_counts),required) || anyNA(page_counts)) return(FALSE)
  if (!is.numeric(page_counts$n) || any(page_counts$n<0 | page_counts$n!=floor(page_counts$n))) return(FALSE)
  sort_rows <- function(x) x[do.call(order,unname(x[required[1:3]])),required,drop=FALSE]
  expected <- sort_rows(expected);actual <- sort_rows(page_counts)
  rownames(expected)<-NULL;rownames(actual)<-NULL
  isTRUE(all.equal(expected,actual,check.attributes=FALSE)) &&
    sum(actual$n)==sum(ledger$decision %in% c("review","remove"))
}


proof_ledger_matches <- function(flags, ledger) {
  required <- c("respondent_id","source","decision","reasons",grep("^flag_",names(flags),value=TRUE))
  if (!is.data.frame(flags) || !is.data.frame(ledger) ||
      !all(required %in% names(flags)) || !all(required %in% names(ledger)) ||
      nrow(flags)!=nrow(ledger) || anyNA(flags$respondent_id) || anyNA(ledger$respondent_id) ||
      anyDuplicated(flags$respondent_id) || anyDuplicated(ledger$respondent_id)) return(FALSE)
  at <- match(flags$respondent_id,ledger$respondent_id)
  if(anyNA(at)) return(FALSE)
  for(name in required) {
    a<-flags[[name]];b<-ledger[[name]][at]
    if(startsWith(name,"flag_")) {
      valid_flag <- function(x) is.logical(x) ||
        (is.numeric(x) && all(is.na(x) | x %in% c(0,1))) ||
        (is.character(x) && all(is.na(x) | x %in% c("TRUE","FALSE")))
      if(!valid_flag(a) || !valid_flag(b))return(FALSE)
      a<-as.logical(a);b<-as.logical(b)
    } else {a<-as.character(a);b<-as.character(b)}
    if(!isTRUE(all.equal(unname(a),unname(b),check.attributes=FALSE)))return(FALSE)
  }
  TRUE
}
