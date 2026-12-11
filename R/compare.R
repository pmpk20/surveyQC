qc_compare_time <- function(x) {
  if(inherits(x,"POSIXt"))return(as.numeric(x))
  suppressWarnings(as.numeric(as.POSIXct(as.character(x),tz="UTC",format="%Y-%m-%d %H:%M:%S")))
}

#' Compare respondents using local survey evidence
#'
#' Comparative flags are contextual, never independent removal votes. No IP,
#' network, VPN or external lookup is used. A matched device is not a person.
#' @param responses Standardised response data with unique respondent_id.
#' @param grids,open_text Declared comparable grid columns and open-text fields.
#' @param batch Batch/source column, NULL disables batch checks.
#' @param match_on Complete, exactly matching device/linkage columns for pair
#'   candidates. IP/network fields are rejected. NULL disables pair checks.
#' @param exclude_pairs Optional local two-column respondent_id/other_id table
#'   of known household/referral pairs. Excluded pairs never trigger pair flags.
#' @param previous Optional previous-wave data; no automatic linkage is inferred.
#' @param links Explicit respondent_id/previous_id mapping, one link per current
#'   respondent. Previous IDs must be unique. Partial linkage is allowed.
#' @param stable Named character vector current-field = previous-field. Use only
#'   fields you explicitly expect to be stable; change is not evidence of fraud.
#' @param minimum_batch Minimum batch and comparison-group sizes.
#' @param concentration Minimum batch proportion for a concentration signal.
#' @param excess Minimum excess proportion against all other batches.
#' @param arrival_hours Arrival concentration window and device candidate start gap.
#' @param min_shared Minimum answered grid items for a pair comparison.
#' @param agreement Minimum answer agreement; also must exceed the empirical
#'   null quantile. This is not an estimated probability of duplicate identity.
#' @param null_pairs Maximum deterministic, seeded reference-pair sample size.
#' @param null_quantile Reference agreement quantile, default .99.
#' @param max_group Maximum complete fingerprint/linkage group size (default 10).
#'   Larger groups are skipped before enumerating any pairs; coverage records them.
#' @param max_pairs Candidate-pair cap. Truncation warns and is recorded in coverage.
#' @param phrase_words Shared phrase length, at least three words.
#' @param phrase_fraction Maximum fraction of answered respondents sharing a
#'   phrase. The respondent flag requires wording shared within an eligible matched
#'   pair. Filler/short answers are excluded. Global word/phrase tables remain
#'   descriptive; shared wording is not AI detection.
#' @return List: flags (one row per case), pairs, batches, waves, phrases,
#'   coverage and null_reference. All are private local evidence tables.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2", "case3"),
#'                 device_key = c("device1", "device1", "device2"),
#'                 start_time = as.POSIXct("2026-01-01 12:00:00", tz = "UTC") + c(0, 30, 600),
#'                 duration_seconds = 120, item_1 = c(1, 1, 3), item_2 = c(2, 2, 4))
#' evidence <- qc_compare(d, grids = list(attitude = c("item_1", "item_2")),
#'                        batch = NULL, match_on = "device_key", min_shared = 2)
#' evidence$pairs
#' @export
qc_compare <- function(responses, grids=list(), open_text=character(), batch="source",
  match_on=c("MetaInfo_Resolution","MetaInfo_Operating System","MetaInfo_Browser","MetaInfo_Version"),
  exclude_pairs=NULL, previous=NULL, links=NULL, stable=character(),
  minimum_batch=20, concentration=.8, excess=.35, arrival_hours=24,
  min_shared=20, agreement=.95, null_pairs=1000, null_quantile=.99,
  max_pairs=50000, max_group=10, phrase_words=3, phrase_fraction=.1) {
  grids<-qc_non_slider_grids(grids)
  d<-tibble::as_tibble(responses);n<-nrow(d)
  if(!"respondent_id" %in% names(d) || anyNA(d$respondent_id) || anyDuplicated(d$respondent_id))
    stop("Comparisons require unique, nonmissing respondent_id.",call.=FALSE)
  for(name in c("minimum_batch","min_shared","null_pairs","max_pairs","max_group","phrase_words")) {
    x<-get(name);if(length(x)!=1L || !is.finite(x) || x<1 || x!=floor(x))stop(name," must be a positive integer.",call.=FALSE)
  }
  if(phrase_words<3 || minimum_batch<2)stop("phrase_words >=3 and minimum_batch >=2 are required.",call.=FALSE)
  for(name in c("concentration","excess","agreement","null_quantile","phrase_fraction")) {
    x<-get(name);if(length(x)!=1L || !is.finite(x) || x<=0 || x>1)stop(name," must be in (0,1].",call.=FALSE)
  }
  if(length(arrival_hours)!=1L || !is.finite(arrival_hours) || arrival_hours<=0)stop("arrival_hours must be positive.",call.=FALSE)
  if(any(qc_setup_field_key(match_on) %in% c("ip","ipaddress","asn","vpn") | grepl("network|proxy|hosting",match_on,ignore.case=TRUE)))stop("IP/network matching is out of scope; supply device/linkage fields.",call.=FALSE)
  fingerprint_fields<-c("MetaInfo_Resolution","MetaInfo_Operating System","MetaInfo_Browser","MetaInfo_Version")
  if(setequal(match_on,fingerprint_fields) && qc_identifier_availability(d)$fingerprint) {
    cli::cli_inform("Device fingerprint comparisons disabled: dominant fingerprint treated as anonymised.")
    match_on<-NULL
  }
  ids<-as.character(d$respondent_id)
  f<-data.frame(respondent_id=ids)
  for(col in c("batch","duplicate","overlap","phrase","wave","overlap_phrase"))f[[paste0("flag_context_",col)]]<-rep(FALSE,n)
  f$comparison_group_skipped<-rep(FALSE,n)
  f$comparison_batch_signals<-integer(n);f$comparison_pair_count<-integer(n)
  f$comparison_batch_evaluated<-f$comparison_pair_evaluated<-f$comparison_wave_evaluated<-rep(FALSE,n)
  f$comparison_phrase_evaluated<-f$comparison_overlap_evaluated<-rep(FALSE,n)
  f$comparison_batch_metrics<-f$comparison_wave_fields<-rep("",n)
  start<-if("start_time" %in% names(d))qc_compare_time(d$start_time) else rep(NA_real_,n)
  duration<-if("duration_seconds" %in% names(d))qc_numeric_input(d$duration_seconds,"duration_seconds","Comparison") else rep(NA_real_,n)
  end_column<-intersect(c("end_time","EndDate","end_date"),names(d))
  recorded_end<-if(length(end_column))qc_compare_time(d[[end_column[1]]]) else rep(NA_real_,n)
  measured<-is.finite(recorded_end) & is.finite(start) & recorded_end>=start
  end<-start+duration;end[!is.finite(duration) | duration<0]<-NA_real_
  end[measured]<-recorded_end[measured]
  end_basis<-ifelse(measured,paste0("recorded ",if(length(end_column))end_column[1] else "end"),"start + elapsed duration (estimated)")
  batches<-data.frame(batch=character(),metric=character(),value=character(),n=integer(),outside_n=integer(),proportion=double(),outside_proportion=double(),signal=logical())
  majority<-function(x) {x<-as.character(x);x<-x[!is.na(x) & nzchar(x)];if(!length(x))NA_real_ else max(table(x))/length(x)}
  arrival<-function(x) {
    x<-sort(x[is.finite(x)]);if(!length(x))return(NA_real_)
    right<-findInterval(x+arrival_hours*3600,x);max(right-seq_along(x)+1L)/length(x)
  }
  if(!is.null(batch)) {
    if(length(batch)!=1L || !batch %in% names(d))stop("batch must name a present column, or NULL.",call.=FALSE)
    group<-as.character(d[[batch]])
    # The metrics do not depend on the batch, so compute them once.
    metrics<-list(arrival=start)
    for(col in intersect(c("MetaInfo_Operating System","Q_PrivateBrowserDetected"),names(d)))metrics[[col]]<-d[[col]]
    for(col in intersect(open_text,names(d))) {
      text<-as.character(d[[col]]);answered<-!is.na(text) & nzchar(trimws(text))
      words<-lengths(strsplit(ifelse(answered,text,""),"[[:space:]]+"))
      style<-rep(NA,n);eligible<-answered & words>=4
      style[eligible]<-text[eligible]==tolower(text[eligible]) & !grepl("[.!?]",text[eligible])
      metrics[[paste0("text_style:",col)]]<-style
    }
    for(g in unique(group[!is.na(group) & nzchar(group)])) {
      at<-which(!is.na(group) & group==g);other<-which(!is.na(group) & nzchar(group) & group!=g)
      if(length(at)<minimum_batch || length(other)<minimum_batch)next
      for(metric in names(metrics)) {
        x<-metrics[[metric]];rate<-if(metric=="arrival")arrival else majority
        valid<-if(metric=="arrival")is.finite(x) else !is.na(x) & nzchar(trimws(as.character(x)))
        a<-sum(valid[at]);b<-sum(valid[other]);p<-rate(x[at]);q<-rate(x[other])
        value<-if(metric=="arrival")paste0("within ",arrival_hours," hours") else "TRUE"
        if(metric=="MetaInfo_Operating System" && a>0) {
          counts<-table(as.character(x[at][valid[at]]));value<-names(counts)[which.max(counts)]
          p<-mean(as.character(x[at][valid[at]])==value)
          q<-if(b)mean(as.character(x[other][valid[other]])==value) else NA_real_
        }
        signal<-a>=minimum_batch && b>=minimum_batch && is.finite(p) && is.finite(q) && p>=concentration && p-q>=excess
        # Private browsing must be unusually present, not unusually absent.
        if(metric=="Q_PrivateBrowserDetected" || startsWith(metric,"text_style:")) {
          p<-if(a)mean(qc_as_flag(x[at][valid[at]])) else NA_real_
          q<-if(b)mean(qc_as_flag(x[other][valid[other]])) else NA_real_
          signal<-a>=minimum_batch && b>=minimum_batch && is.finite(p) && is.finite(q) && p>=concentration && p-q>=excess
        }
        batches<-rbind(batches,data.frame(batch=g,metric=metric,value=value,n=a,outside_n=b,proportion=p,outside_proportion=q,signal=signal))
      }
      f$comparison_batch_signals[at]<-sum(batches$signal[batches$batch==g])
      f$comparison_batch_evaluated[at]<-sum(batches$n[batches$batch==g]>=minimum_batch & batches$outside_n[batches$batch==g]>=minimum_batch)>=2
      signalled<-which(batches$batch==g & batches$signal)
      if(length(signalled))f$comparison_batch_metrics[at]<-paste(
        paste0(batches$metric[signalled],"=",batches$value[signalled]),collapse="; ")
      f$flag_context_batch[at]<-f$comparison_batch_signals[at]>=2L
    }
  }
  # Seeded reference sampling leaves the caller's RNG state unchanged.
  old<-if(exists(".Random.seed",.GlobalEnv))get(".Random.seed",.GlobalEnv) else NULL
  on.exit(if(is.null(old)){if(exists(".Random.seed",.GlobalEnv))rm(".Random.seed",envir=.GlobalEnv)} else assign(".Random.seed",old,.GlobalEnv),add=TRUE)
  set.seed(1)
  cols<-unique(unlist(grids,use.names=FALSE))
  if(any(!cols %in% names(d)))stop("Comparison grid column is missing.",call.=FALSE)
  x<-if(length(cols))as.matrix(as.data.frame(lapply(cols,function(col)qc_numeric_input(d[[col]],col,"Comparison grid")))) else matrix(numeric(),n,0)
  pair_values<-function(i,j) {
    if(!length(i) || !ncol(x))return(data.frame(shared=rep(0L,length(i)),agreement=rep(NA_real_,length(i))))
    a<-x[i,,drop=FALSE];b<-x[j,,drop=FALSE];ok<-is.finite(a) & is.finite(b);shared<-rowSums(ok)
    same<-a==b;same[!ok]<-FALSE
    data.frame(shared=shared,agreement=ifelse(shared>=min_shared,rowSums(same)/shared,NA_real_))
  }
  null<-numeric()
  if(n>=2 && ncol(x)>=min_shared) {
    ri<-sample.int(n,null_pairs,replace=TRUE);rj<-sample.int(n-1L,null_pairs,replace=TRUE);rj<-rj+(rj>=ri)
    null<-pair_values(ri,rj)$agreement;null<-null[is.finite(null)]
  }
  cutoff<-if(length(null)>=100)as.numeric(stats::quantile(null,null_quantile,names=FALSE)) else NA_real_
  f$comparison_reference_cutoff<-rep(cutoff,n)
  pairs<-data.frame(respondent_id=character(),other_id=character(),shared=integer(),agreement=double(),
    reference_cutoff=double(),null_tail=double(),overlap_seconds=double(),end_basis=character(),excluded=logical(),duplicate_candidate=logical(),shared_phrase=logical(),overlap_phrase=logical())
  ii<-jj<-integer();possible<-0;truncated<-FALSE;skipped_groups<-skipped_respondents<-0L
  if(length(match_on) && all(match_on %in% names(d))) {
    complete<-Reduce(`&`,lapply(d[match_on],function(z)!is.na(z) & nzchar(trimws(as.character(z)))))
    keys<-do.call(paste,c(lapply(d[match_on],as.character),sep="\r"))
    groups<-split(which(complete),keys[complete])
    skipped<-lengths(groups)>max_group
    skipped_groups<-sum(skipped);skipped_respondents<-sum(lengths(groups)[skipped])
    f$comparison_group_skipped[unlist(groups[skipped],use.names=FALSE)]<-TRUE
    for(group in groups[!skipped]) {
      if(length(group)<2)next
      for(k in seq_len(length(group)-1L)) {
        i<-group[k];j<-group[seq.int(k+1L,length(group))]
        eligible<-!is.finite(start[i]) | !is.finite(start[j]) | abs(start[i]-start[j])<=arrival_hours*3600
        j<-j[eligible];possible<-possible+length(j)
        take<-min(length(j),max_pairs-length(ii))
        if(take>0){ii<-c(ii,rep(i,take));jj<-c(jj,j[seq_len(take)])}
      }
    }
    truncated<-possible>max_pairs
    if(truncated)warning("Comparison pairs truncated at max_pairs; inspect coverage before interpreting unflagged cases.",call.=FALSE)
  }
  if(length(ii)) {
    excluded<-rep(FALSE,length(ii))
    if(!is.null(exclude_pairs)) {
      if(!all(c("respondent_id","other_id") %in% names(exclude_pairs)))stop("exclude_pairs needs respondent_id and other_id.",call.=FALSE)
      key<-function(a,b)paste(pmin(a,b),pmax(a,b),sep="\r")
      excluded<-key(ids[ii],ids[jj]) %in% key(as.character(exclude_pairs$respondent_id),as.character(exclude_pairs$other_id))
    }
    f$comparison_pair_count<-tabulate(c(ii,jj),nbins=n)
    f$comparison_pair_evaluated[unique(c(ii,jj))]<-TRUE
    v<-pair_values(ii,jj)
    overlap<-pmax(0,pmin(end[ii],end[jj])-pmax(start[ii],start[jj]))
    candidate<-!excluded & is.finite(v$agreement) & is.finite(cutoff) & v$agreement>=agreement & v$agreement>cutoff
    tail<-vapply(v$agreement,function(z)if(is.finite(z) && length(null))(1+sum(null>=z))/(1+length(null)) else NA_real_,0)
    pairs<-data.frame(respondent_id=ids[ii],other_id=ids[jj],v,reference_cutoff=cutoff,null_tail=tail,
      overlap_seconds=overlap,end_basis=ifelse(measured[ii] & measured[jj],paste0("recorded ",end_column[1]),"includes start + elapsed duration estimate"),excluded=excluded,duplicate_candidate=candidate,shared_phrase=FALSE,overlap_phrase=FALSE)
    f$flag_context_duplicate[unique(c(ii[candidate],jj[candidate]))]<-TRUE
    evaluated<-is.finite(overlap) & !excluded
    f$comparison_overlap_evaluated[unique(c(ii[evaluated],jj[evaluated]))]<-TRUE
    over<-!excluded & is.finite(overlap) & overlap>0
    f$flag_context_overlap[unique(c(ii[over],jj[over]))]<-TRUE
  }
  phrases<-data.frame(field=character(),kind=character(),phrase=character(),n=integer(),fraction=double())
  for(col in intersect(open_text,names(d))) {
    text<-tolower(trimws(as.character(d[[col]])));text[is.na(text)]<-""
    clean<-qc_normalise_text(text)
    fillers<-eval(formals(qc_text)$filler);praise<-eval(formals(qc_text)$praise_phrases)
    text_words<-lengths(strsplit(clean," +"))
    excluded<-clean %in% qc_normalise_text(fillers)
    for(phrase in qc_normalise_text(praise))excluded<-excluded | (text_words<=length(strsplit(phrase," +")[[1]])+4L &
      grepl(paste0(" ",phrase," "),paste0(" ",clean," "),fixed=TRUE))
    clean[excluded]<-""
    tokens<-strsplit(clean,"[[:space:]]+")
    sizes<-lengths(tokens);flat<-unlist(tokens,use.names=FALSE)
    grams<-pmax(0L,sizes-phrase_words+1L);grams[sizes<max(4,phrase_words)]<-0L
    index<-rep(seq_len(n),grams)
    start<-sequence(grams)+rep(c(0L,utils::head(cumsum(sizes),-1L)),grams)
    value<-do.call(paste,c(lapply(seq_len(phrase_words),function(k)flat[start+k-1L]),sep=" "))
    keep<-!duplicated(data.frame(row=index,phrase=value))
    index<-index[keep];value<-value[keep]
    f$comparison_phrase_evaluated<-f$comparison_phrase_evaluated | (lengths(tokens)>=max(4,phrase_words) & sum(lengths(tokens)>=max(4,phrase_words))>=2)
    word_index<-rep(seq_len(n),sizes)
    keep_word<-nchar(flat)>=8 & !duplicated(data.frame(row=word_index,word=flat))
    word_value<-flat[keep_word]
    word_counts<-table(word_value);denom<-sum(nzchar(text))
    rare<-names(word_counts)[word_counts>=2 & word_counts/denom<=phrase_fraction]
    if(length(rare))phrases<-rbind(phrases,data.frame(field=col,kind="shared word (descriptive only)",phrase=rare,
      n=as.integer(word_counts[rare]),fraction=as.numeric(word_counts[rare])/denom))
    if(!length(value))next
    count<-table(value);denom<-sum(nzchar(text));eligible<-names(count)[count>=2 & count/denom<=phrase_fraction]
    if(length(eligible)) {
      # Require the uncommon phrase to belong to BOTH members of this same pair,
      # in the same question. A phrase shared with some third person is insufficient.
      if(length(ii)) {
        # Expand eligible respondent/phrase postings once, not once per pair.
        phrase_id<-match(value,eligible);keep<-!is.na(phrase_id)
        postings<-split(phrase_id[keep],index[keep])
        lens<-tabulate(index[keep],nbins=n)
        at<-which(!pairs$excluded & lens[ii]>0L & lens[jj]>0L)
        if(length(at)) {
          left<-lens[ii[at]];right<-lens[jj[at]]
          shorter<-ifelse(left<=right,ii[at],jj[at]);other<-ifelse(left<=right,jj[at],ii[at])
          ids_for_pair<-unlist(postings[as.character(shorter)],use.names=FALSE)
          pair_row<-rep(seq_along(at),pmin(left,right))
          keys<-paste(index[keep],phrase_id[keep],sep=":")
          hits<-!is.na(match(paste(other[pair_row],ids_for_pair,sep=":"),keys))
          pairs$shared_phrase[at[unique(pair_row[hits])]]<-TRUE
        }
      }
      phrases<-rbind(phrases,data.frame(field=col,kind="shared phrase",phrase=eligible,n=as.integer(count[eligible]),fraction=as.numeric(count[eligible])/denom))
    }
  }
  f$comparison_phrase_evaluated<-f$comparison_phrase_evaluated & f$comparison_pair_evaluated
  if(length(ii)) {
    shared_pair<-pairs$shared_phrase & !pairs$excluded
    f$flag_context_phrase[unique(c(ii[shared_pair],jj[shared_pair]))]<-TRUE
    pairs$overlap_phrase<-!pairs$excluded & is.finite(pairs$overlap_seconds) & pairs$overlap_seconds>0 & pairs$shared_phrase
    f$flag_context_overlap_phrase[unique(c(ii[pairs$overlap_phrase],jj[pairs$overlap_phrase]))]<-TRUE
  }
  waves<-data.frame(respondent_id=character(),previous_id=character(),field=character(),current_value=character(),previous_value=character(),inconsistent=logical())
  if(length(stable) || !is.null(links) || !is.null(previous)) {
    if(is.null(previous) || is.null(links) || !length(stable) || is.null(names(stable)) || any(!nzchar(names(stable))))
      stop("Cross-wave comparison needs previous, explicit links and named stable fields.",call.=FALSE)
    if(!all(c("respondent_id","previous_id") %in% names(links)) || !"respondent_id" %in% names(previous) ||
       anyNA(links$respondent_id) || anyNA(links$previous_id) || anyDuplicated(links$respondent_id) || anyNA(previous$respondent_id) || anyDuplicated(previous$respondent_id))
      stop("Wave links require unique current IDs and unique previous respondent IDs.",call.=FALSE)
    at<-match(links$respondent_id,ids);before<-match(links$previous_id,previous$respondent_id)
    if(anyNA(at) || anyNA(before))stop("Wave links contain unmatched IDs.",call.=FALSE)
    f$comparison_wave_evaluated[at]<-FALSE
    repeated<-duplicated(links$previous_id) | duplicated(links$previous_id,fromLast=TRUE)
    if(any(repeated)) {
      f$flag_context_wave[at[repeated]]<-TRUE
      f$comparison_wave_evaluated[at[repeated]]<-TRUE
      waves<-rbind(waves,data.frame(respondent_id=ids[at[repeated]],previous_id=as.character(links$previous_id[repeated]),
        field="multiple current links to one prior respondent",current_value="multiple current links",previous_value="one prior respondent",inconsistent=TRUE))
    }
    for(field in names(stable)) {
      oldfield<-stable[[field]]
      if(!field %in% names(d) || !oldfield %in% names(previous))stop("Missing stable comparison field.",call.=FALSE)
      a<-trimws(as.character(d[[field]][at]));b<-trimws(as.character(previous[[oldfield]][before]))
      comparable<-!is.na(a) & !is.na(b) & nzchar(a) & nzchar(b)
      f$comparison_wave_evaluated[at[comparable]]<-TRUE
      differs<-comparable & a!=b
      f$flag_context_wave[at[differs]]<-TRUE
      f$comparison_wave_fields[at[differs]]<-paste0(f$comparison_wave_fields[at[differs]],
        ifelse(nzchar(f$comparison_wave_fields[at[differs]]),"; ",""),field)
      waves<-rbind(waves,data.frame(respondent_id=ids[at],previous_id=as.character(links$previous_id),field=field,current_value=a,previous_value=b,inconsistent=differs))
    }
  }
  list(flags=tibble::as_tibble(f),pairs=tibble::as_tibble(pairs),batches=tibble::as_tibble(batches),
    phrases=tibble::as_tibble(phrases),waves=tibble::as_tibble(waves),
    coverage=data.frame(skipped_groups=skipped_groups,skipped_respondents=skipped_respondents,max_group=max_group,candidate_pairs=possible,inspected_pairs=length(ii),truncated=truncated,
      fingerprint_available=length(match_on)>0 && all(match_on %in% names(d)),reference_pairs=length(null)),
    null_reference=data.frame(agreement=null))
}
