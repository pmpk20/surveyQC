# Dominance is measured among nonblank observed values, never inferred from IDs.
qc_identifier_availability <- function(d) {
  dominant<-function(x) {
    x<-trimws(as.character(x));x<-x[!is.na(x) & nzchar(x)]
    length(x)>0L && max(table(x))>length(x)*.5
  }
  fields<-c("MetaInfo_Resolution","MetaInfo_Operating System","MetaInfo_Browser","MetaInfo_Version")
  fingerprint<-FALSE
  if(all(fields %in% names(d))) {
    values<-lapply(d[fields],function(x)trimws(as.character(x)))
    complete<-Reduce(`&`,lapply(values,function(x)!is.na(x) & nzchar(x)))
    if(any(complete))fingerprint<-dominant(do.call(paste,c(lapply(values,`[`,complete),sep="\r")))
  }
  list(ip="ip_address" %in% names(d) && dominant(d$ip_address),fingerprint=fingerprint)
}

qc_ipv4_number <- function(ip) {
  ip <- trimws(as.character(ip)); out <- rep(NA_real_,length(ip))
  good <- which(!is.na(ip) & grepl("^[0-9]{1,3}(\\.[0-9]{1,3}){3}$",ip))
  if (!length(good)) return(out)
  octets <- do.call(rbind,lapply(strsplit(ip[good],".",fixed=TRUE),as.numeric))
  valid <- rowSums(octets>255)==0L
  out[good[valid]] <- as.numeric(octets[valid,,drop=FALSE] %*% c(16777216,65536,256,1))
  out
}

qc_hosting_ip <- function(ip, asn_table) {
  result <- rep(FALSE,length(ip))
  if (is.null(asn_table)) return(result)
  if (!is.data.frame(asn_table) || !all(c("start","end","is_hosting") %in% names(asn_table))) stop("asn_table must be a data frame with start, end and is_hosting columns.")
  start <- qc_ipv4_number(asn_table$start); end <- qc_ipv4_number(asn_table$end)
  if (anyNA(start) || anyNA(end) || any(start>end)) stop("asn_table ranges must be valid ordered IPv4 addresses.")
  if (!is.logical(asn_table$is_hosting) || anyNA(asn_table$is_hosting)) stop("asn_table$is_hosting must contain TRUE or FALSE.")
  keep <- which(asn_table$is_hosting)
  if (!length(keep)) return(result)
  keep <- keep[order(start[keep],end[keep])]
  # Union overlapping hosting ranges before binary interval lookup. Non-hosting
  # ranges never override an explicitly supplied overlapping hosting range.
  merged_start <- merged_end <- numeric(length(keep)); count <- 0L
  for (k in keep) {
    if (count>0L && start[k]<=merged_end[count]+1) merged_end[count] <- max(merged_end[count],end[k])
    else {
      count <- count+1L; merged_start[count] <- start[k]; merged_end[count] <- end[k]
    }
  }
  merged_start <- merged_start[seq_len(count)]; merged_end <- merged_end[seq_len(count)]
  address <- qc_ipv4_number(ip); valid <- which(!is.na(address))
  index <- findInterval(address[valid],merged_start)
  result[valid] <- index>0L & address[valid]<=merged_end[pmax(index,1L)]
  result
}

# Flag every member of any qualifying rolling time window, not just windows
# anchored to a fixed day or the first arrival in a long device chain.
qc_device_cluster <- function(responses, minimum, hours) {
  n <- nrow(responses); out <- rep(FALSE,n)
  if (!is.numeric(minimum) || length(minimum)!=1L || !is.finite(minimum) || minimum<1 || minimum!=floor(minimum)) stop("device_cluster_min must be a positive integer.")
  if (!is.numeric(hours) || length(hours)!=1L || !is.finite(hours) || hours<0) stop("device_cluster_hours must be a non-negative finite number.")
  fields <- c("source", "MetaInfo_Resolution", "MetaInfo_Operating System", "MetaInfo_Browser", "MetaInfo_Version")
  if (!all(c(fields,"start_time") %in% names(responses))) return(out)
  complete <- rep(TRUE,n)
  values <- lapply(responses[fields],function(x) trimws(as.character(x)))
  for (x in values) complete <- complete & !is.na(x) & nzchar(x)
  start <- responses$start_time
  if (!inherits(start,"POSIXt")) start <- suppressWarnings(as.POSIXct(as.character(start),tz="UTC",format="%Y-%m-%d %H:%M:%S"))
  start <- as.numeric(start); complete <- complete & is.finite(start)
  if (!any(complete)) return(out)
  keys <- do.call(paste,c(values,sep="\r"))
  for (ii in split(which(complete),keys[complete])) {
    if (length(ii)<minimum) next
    ii <- ii[order(start[ii])]; times <- start[ii]
    change <- integer(length(ii)+1L); left <- 1L
    for (right in seq_along(ii)) {
      while (times[right]-times[left]>hours*3600) left <- left+1L
      if (right-left+1L>=minimum) {
        change[left] <- change[left]+1L
        change[right+1L] <- change[right+1L]-1L
      }
    }
    out[ii] <- cumsum(change)[seq_along(ii)]>0L
  }
  out
}

#' Check platform fraud and identity signals
#' @param responses Responses with standard column names.
#' @param bounding_box Optional named numeric vector with latitude_min,
#'   latitude_max, longitude_min and longitude_max.
#' @param recaptcha_min Minimum acceptable reCAPTCHA score; default 0.5 (Qualtrics).
#' @param duplicate_score_min RelevantID duplicate threshold; default 75 (Qualtrics).
#' @param fraud_score_min RelevantID fraud threshold; default 30 (Qualtrics).
#' @param shared_ip_min Minimum completes sharing an IP; default 2.
#' @param asn_table Optional offline data frame of IPv4 start/end ranges and logical is_hosting. No table is shipped or downloaded; IPv6 and unknown addresses do not flag.
#' @param device_cluster_min Minimum complete matching device fingerprints within source (default 5).
#' @param device_cluster_hours Maximum span in hours for a qualifying device cluster (default 24).
#' @param duplicate_respondent_strong Whether Q_DuplicateRespondent is a strong signal rather than weak (default FALSE). The setting is attached to the result for qc_decide.
#' @return Tibble of respondent IDs, measures and flags. Input rows are treated as completes. flag_same_device combines shared IP, duplicate respondent and ballot-box cookie; the underlying flags remain for reporting only.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2"),
#'                 Q_RecaptchaScore = c(0.2, 0.9))
#' qc_identity(d)[c("respondent_id", "flag_recaptcha")]
#' @export
qc_identity <- function(responses, bounding_box = NULL, recaptcha_min = .5,
                        duplicate_score_min = 75, fraud_score_min = 30,
                        shared_ip_min = 2, duplicate_respondent_strong = FALSE,
                        device_cluster_min = 5, device_cluster_hours = 24, asn_table = NULL) {
  n <- nrow(responses)
  get <- function(name) if (name %in% names(responses)) responses[[name]] else rep(NA, n)
  number <- function(name) suppressWarnings(as.numeric(as.character(get(name))))
  yes <- function(name) !is.na(get(name)) & tolower(trimws(as.character(get(name)))) %in% c("1", "true", "yes")
  recaptcha <- number("Q_RecaptchaScore")
  # Qualtrics stores scores as single-precision floats (0.9 arrives as 0.8999999761), so round before comparing.
  recaptcha <- round(recaptcha, 2)
  duplicate <- number("Q_RelevantIDDuplicateScore")
  fraud <- number("Q_RelevantIDFraudScore")
  ip <- trimws(as.character(get("ip_address")))
  valid <- !is.na(ip) & nzchar(ip)
  ip_count <- integer(n)
  identifiers<-qc_identifier_availability(responses)
  if(identifiers$ip)cli::cli_inform("IP matching disabled: one value covers more than 50% of observed rows; treated as anonymised.")
  if(identifiers$fingerprint)cli::cli_inform("Device fingerprint matching disabled: one fingerprint covers more than 50% of observed rows; treated as anonymised.")
  if(!identifiers$ip)ip_count[valid] <- as.integer(table(ip[valid])[ip[valid]])
  outside <- rep(FALSE, n)
  latitude <- number("latitude"); longitude <- number("longitude")
  if (!is.null(bounding_box)) {
    required <- c("latitude_min", "latitude_max", "longitude_min", "longitude_max")
    if (!all(required %in% names(bounding_box))) stop("bounding_box must name latitude_min, latitude_max, longitude_min and longitude_max.")
    outside <- !is.na(latitude) & !is.na(longitude) &
      (latitude < bounding_box[["latitude_min"]] | latitude > bounding_box[["latitude_max"]] |
       longitude < bounding_box[["longitude_min"]] | longitude > bounding_box[["longitude_max"]])
  }
  out <- tibble::tibble(respondent_id = get("respondent_id"), recaptcha_score = recaptcha,
    relevant_id_duplicate_score = duplicate, relevant_id_fraud_score = fraud,
    shared_ip_count = ip_count, latitude = latitude, longitude = longitude,
    flag_recaptcha = !is.na(recaptcha) & recaptcha < recaptcha_min,
    flag_relevant_id_duplicate = (!is.na(duplicate) & duplicate >= duplicate_score_min) | yes("Q_RelevantIDDuplicate"),
    flag_relevant_id_fraud = !is.na(fraud) & fraud >= fraud_score_min,
    flag_duplicate_respondent = yes("Q_DuplicateRespondent"),
    flag_ballot_box_stuffing = yes("Q_BallotBoxStuffing"),
    flag_private_browser = yes("Q_PrivateBrowserDetected"),
    flag_device_cluster = if(identifiers$fingerprint)rep(FALSE,n) else qc_device_cluster(responses, device_cluster_min, device_cluster_hours),
    flag_hosting_ip = qc_hosting_ip(ip, asn_table),
    flag_shared_ip = valid & ip_count >= shared_ip_min,
    flag_outside_location = outside)
  out$flag_same_device <- out$flag_shared_ip | out$flag_duplicate_respondent | out$flag_ballot_box_stuffing
  attr(out, "duplicate_respondent_strong") <- isTRUE(duplicate_respondent_strong)
  out
}

#' Find respondents with matching closed responses
#' @param responses Responses with standard respondent_id column.
#' @param grids Named list of closed-item column vectors.
#' @param agreement Minimum agreement proportion; default 0.95 (SurveyEngine).
#' @param min_shared Minimum jointly answered items; default 20 (SurveyEngine).
#' @return Tibble containing maximum agreement, matching-pair count and a flag.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2", "case3"),
#'                 item_1 = c(1, 1, 3), item_2 = c(2, 2, 4))
#' qc_patterning(d, grids = list(attitude = c("item_1", "item_2")), min_shared = 2)
#' @export
qc_patterning <- function(responses, grids = list(), agreement = .95, min_shared = 20) {
  grids<-qc_non_slider_grids(grids)
  n <- nrow(responses)
  cols <- intersect(unique(unlist(grids, use.names = FALSE)), names(responses))
  maximum <- rep(NA_real_, n); count <- integer(n)
  if (n > 1 && length(cols) >= min_shared) {
    x <- as.matrix(responses[, cols, drop = FALSE])
    encoded <- matrix(NA_integer_,n,ncol(x))
    for(j in seq_len(ncol(x))) {
      answered <- !is.na(x[,j]) & x[,j]!=""
      encoded[answered,j] <- match(x[answered,j],unique(x[answered,j]))
    }
    pairs <- .Call(C_qc_patterning,encoded,as.numeric(agreement),as.numeric(min_shared))
    maximum <- pairs[[1]]
    count <- pairs[[2]]
  }
  tibble::tibble(respondent_id = responses$respondent_id,
    maximum_closed_agreement = maximum, matching_response_count = count,
    flag_patterning = count > 0)
}
