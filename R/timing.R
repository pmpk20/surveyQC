#' Check response timing and page engagement
#' @param responses Response data frame.
#' @param columns Column map from [qc_columns()].
#' @param page_times Optional long page table with respondent_id, page, seconds and words.
#' @param by Standard roles used for within-group duration medians.
#' @param fastest_percent Percentage flagged by the rank rule (default 10).
#' @param custom_fraction,minimum_seconds Optional custom fraction of median and absolute minimum; either rule can flag.
#' @param relative_threshold Relative speed threshold, default 2 (Leiner, 2019).
#' @param reading_threshold,reading_mean,reading_sd,reading_z Reading speed parameters: 1000 words/minute, reference mean 300, SD 100, z threshold 2 (SurveyEngine methods).
#' @param minimum_words,minimum_pages Minimum words for reading speed and pages for engagement slope.
#' @param engagement_threshold Maximum slope flagged, default zero (SurveyEngine).
#' @param night_hours Inclusive local start hours, default 1 through 5.
#' @param mouse_rule Mouse check rule: "fraction" (default) flags respondents whose typical page has fewer mouse movements than mouse_fraction of that page's median; "fewest" flags the mouse_fewest_percent of respondents with the fewest movements relative to each page's median.
#' @param mouse_fraction,mouse_fewest_percent Mouse thresholds: default one third of the page median, or the fewest 10 percent.
#' @param mouse_minimum_pages Minimum mouse-recorded pages before a respondent can be flagged, default 3.
#' @param first_click_fraction,first_click_minimum_pages Fast-first-click check: flag respondents whose typical page gets its first click in less than this fraction of the page's median time to first click (default one third, as for the mouse and speeding checks), over at least this many pages (default 3). On one UK panel wave this flagged 1.2 percent of retained desktop and 5.7 percent of retained mobile respondents, and 6 of 20 AI-written responses; 0.4 flagged 2.1 percent, 7.6 percent and 11 of 20.
#' @return Tibble with respondent IDs, measures and flags. Missing inputs disable checks. With PageLog v3 page times (mouse_moves and pointer columns), mouse_relative_moves and flag_mouse_sparse are added. With PageLog v2 or v3 page times (first_click_seconds), first_click_relative and flag_fast_first_click are added.
#' @details Duration fractions are configurable package defaults. Fastest-rank ties are broken by input order. The fastest-rank flag is named flag_speeder_fastest_<p>pct using fastest_percent (including decimal percentages). Repeated visits are summed. Relative speed uses seconds minus hidden_seconds (clamped at zero), with page medians by device. Missing hidden time falls back to elapsed time; zero active time is excluded from relative speed. Reading and engagement retain elapsed seconds. Engagement uses centred OLS with an intercept; constant elapsed page times give an exact zero slope. Local hours use the time zone of start_time (UTC for character values), unless a local_start_hour column from [qc_setup()] is present. The mouse check works like relative speed: there is no universal number of movements, so each page is compared with its own median among respondents who used a mouse on it. Repeated visits are summed. A respondent's measure is the median, over their mouse pages, of their movements divided by the page median (pages whose median is zero are skipped). Pages with no mouse seen (touch screens) are left out, so phone and tablet respondents are never flagged by this check. Agents that drive a browser by script typically make a handful of straight movements per page, while people make dozens (Gordon, 2026, Prolific). The fast-first-click check works the same way on the time from page load to the first click, with page medians by device; the first visit to a page is used. People read before they answer; agents often click almost at once.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2", "case3"),
#'                 duration_seconds = c(300, 600, 660))
#' qc_timing(d)
#' @export
qc_timing <- function(responses, columns = qc_columns(), page_times = NULL,
                      by = c("source", "device"), fastest_percent = 10,
                      custom_fraction = NULL, minimum_seconds = NULL,
                      relative_threshold = 2, reading_threshold = 1000,
                      reading_mean = 300, reading_sd = 100, reading_z = 2,
                      minimum_words = 20, minimum_pages = 5,
                      engagement_threshold = 0, night_hours = 1:5,
                      mouse_rule = c("fraction", "fewest"), mouse_fraction = 1/3,
                      mouse_fewest_percent = 10, mouse_minimum_pages = 3,
                      first_click_fraction = 1/3, first_click_minimum_pages = 3) {
  mouse_rule <- match.arg(mouse_rule)
  if (!is.numeric(fastest_percent) || length(fastest_percent) != 1L ||
      !is.finite(fastest_percent) || fastest_percent < 0 || fastest_percent > 100)
    stop("fastest_percent must be one finite number from 0 to 100.")
  fastest_name <- paste0("flag_speeder_fastest_", format(fastest_percent,
    scientific = FALSE, trim = TRUE, digits = 15, decimal.mark = "."), "pct")
  d <- qc_standardise(responses, columns)
  n <- nrow(d)
  duration_column <- columns$duration_seconds
  if (is.null(duration_column)) duration_column <- "duration_seconds"
  duration <- qc_numeric_input(d$duration_seconds, duration_column, "Timing")
  duration[!is.finite(duration) | duration < 0] <- NA_real_
  by <- intersect(by, names(d))
  group <- if (length(by)) do.call(paste, c(lapply(d[by], function(x) ifelse(is.na(x), "<missing>", as.character(x))), sep = "\r")) else rep("all", n)
  med <- fastest <- rep(NA_real_, n)
  for (ii in split(seq_len(n), group)) {
    ok <- ii[!is.na(duration[ii])]
    if (!length(ok)) next
    med[ii] <- stats::median(duration[ok])
    fastest[ok] <- 0
    count <- ceiling(length(ok) * fastest_percent / 100)
    if (count > 0) fastest[ok[order(duration[ok])][seq_len(min(count, length(ok)))]] <- 1
  }
  flag <- function(x) !is.na(x) & x
  custom <- rep(FALSE, n)
  if (!is.null(custom_fraction)) custom <- custom | flag(duration < med * custom_fraction)
  if (!is.null(minimum_seconds)) custom <- custom | flag(duration < minimum_seconds)
  out <- tibble::tibble(respondent_id = d$respondent_id, duration_seconds = duration,
    duration_group_median_seconds = med,
    flag_speeder_33pct_median = flag(duration < med / 3),
    flag_speeder_48pct_median = flag(duration < med * .48),
    flag_speeder_fastest_10pct = flag(fastest == 1), flag_speeder_custom = custom,
    relative_speed_index = rep(NA_real_, n), reading_words_per_minute = rep(NA_real_, n),
    reading_speed_z = rep(NA_real_, n), page_engagement_slope = rep(NA_real_, n))
  names(out)[names(out) == "flag_speeder_fastest_10pct"] <- fastest_name
  if (!is.null(page_times)) for (col in intersect(c("seconds", "words", "hidden_seconds"), names(page_times)))
    page_times[[col]] <- qc_numeric_input(page_times[[col]], col, "Page timing")
  needed <- c("respondent_id", "page", "seconds")
  if (!is.null(page_times) && all(needed %in% names(page_times)) && nrow(page_times)) {
    fields <- intersect(c("respondent_id","page","seconds","words","hidden_seconds"),names(page_times))
    p <- as.list(page_times[fields])
    hidden <- if ("hidden_seconds" %in% names(p)) p$hidden_seconds else rep(0,length(p$seconds))
    hidden[!is.finite(hidden)] <- 0
    p$active_seconds <- pmax(0,p$seconds - pmax(0,hidden))
    valid <- is.finite(p$seconds) & p$seconds>0 & !is.na(p$respondent_id) & !is.na(p$page)
    p <- lapply(p,`[`,valid)
    if (length(p$seconds)) {
      keys <- paste(p$respondent_id, p$page, sep = "\r")
      if(anyDuplicated(keys)) {
        group <- match(keys,unique(keys))
        first <- !duplicated(group)
        totals <- rowsum(cbind(seconds=p$seconds,active_seconds=p$active_seconds),group,reorder=FALSE)
        p <- list(respondent_id=as.character(p$respondent_id[first]),page=as.character(p$page[first]),
          seconds=unname(totals[,1]),active_seconds=unname(totals[,2]),
          words=if("words" %in% names(p)) p$words[first] else rep(NA_real_,sum(first)))
      } else {
        p$respondent_id <- as.character(p$respondent_id)
        p$page <- as.character(p$page)
        p$words <- if("words" %in% names(p)) p$words else rep(NA_real_,length(p$seconds))
      }
      device <- as.character(d$device[match(p$respondent_id,d$respondent_id)])
      device[is.na(device) | !nzchar(device)] <- "(missing)"
      page_group <- as.integer(interaction(p$page,device,drop=TRUE))
      valid_active <- is.finite(p$active_seconds) & p$active_seconds>0
      page_median <- qc_group_median(p$active_seconds[valid_active],page_group[valid_active],max(page_group))[page_group]
      respondent_group <- match(p$respondent_id,d$respondent_id)
      response_index <- match(d$respondent_id,d$respondent_id)
      active <- valid_active & is.finite(page_median)
      relative_index <- qc_group_median(page_median[active]/p$active_seconds[active],respondent_group[active],n)
      readable <- is.finite(p$words) & p$words>=minimum_words
      reading_speed <- qc_group_median(p$words[readable]/p$seconds[readable]*60,respondent_group[readable],n)
      eligible <- is.finite(p$words) & p$words>0 & !is.na(respondent_group)
      engagement_slope <- rep(NA_real_,n)
      if(any(eligible)) {
        g <- respondent_group[eligible]
        x <- log(p$words[eligible]); y <- log(p$seconds[eligible])
        count <- tabulate(g,nbins=n)
        sums <- rowsum(cbind(x,y),g,reorder=TRUE)
        ids <- as.integer(rownames(sums))
        centres <- sums/count[ids]
        centred_x <- x-centres[match(g,ids),1]
        centred_y <- y-centres[match(g,ids),2]
        products <- rowsum(cbind(centred_x*centred_y,centred_x^2),g,reorder=TRUE)
        # Equal words have exactly zero centred variance for meaningful page counts.
        varied_words <- qc_group_varies(p$words[eligible],g,n)
        flat_seconds <- !qc_group_varies(p$seconds[eligible],g,n)
        valid <- count[ids]>=minimum_pages & varied_words[ids] & products[,2]>0
        engagement_slope[ids[valid]] <- products[valid,1]/products[valid,2]
        engagement_slope[ids[valid & flat_seconds[ids]]] <- 0
      }
      out$relative_speed_index <- relative_index[response_index]
      out$reading_words_per_minute <- reading_speed[response_index]
      out$page_engagement_slope <- engagement_slope[response_index]
    }
  }
  out$reading_speed_z <- (out$reading_words_per_minute - reading_mean) / reading_sd
  out$flag_relative_speed <- flag(out$relative_speed_index > relative_threshold)
  out$flag_reading_speed <- flag(out$reading_words_per_minute > reading_threshold | out$reading_speed_z > reading_z)
  out$flag_page_engagement <- flag(out$page_engagement_slope <= engagement_threshold)
  start <- d$start_time
  if (!inherits(start, "POSIXt")) start <- suppressWarnings(as.POSIXct(as.character(start), tz = "UTC", format = "%Y-%m-%d %H:%M:%S"))
  out$start_hour <- suppressWarnings(as.integer(format(start, "%H")))
  # qc_setup() supplies local_start_hour (NA when respondents' zones are unknown).
  out$local_start_hour <- if ("local_start_hour" %in% names(d)) suppressWarnings(as.integer(d$local_start_hour)) else out$start_hour
  out$flag_night_start <- flag(out$local_start_hour %in% night_hours)
  first_click <- qc_first_click_relative(page_times, out$respondent_id, d$device, first_click_minimum_pages)
  if (!is.null(first_click)) {
    out$first_click_relative <- first_click
    out$flag_fast_first_click <- flag(first_click < first_click_fraction)
  }
  mouse <- qc_mouse_relative(page_times, out$respondent_id, mouse_minimum_pages)
  if (!is.null(mouse)) {
    out$mouse_relative_moves <- mouse
    out$flag_mouse_sparse <- if (mouse_rule == "fraction") flag(mouse < mouse_fraction) else {
      ok <- which(is.finite(mouse)); fewest <- rep(FALSE, n)
      count <- ceiling(length(ok) * mouse_fewest_percent / 100)
      if (count > 0) fewest[ok[order(mouse[ok])][seq_len(min(count, length(ok)))]] <- TRUE
      fewest
    }
  }
  out
}

# Median over a respondent's pages of (first-click seconds / page-by-device median).
# Uses the first recorded visit to each page. NULL when first_click_seconds is absent.
qc_first_click_relative <- function(page_times, ids, device, minimum_pages = 3) {
  if (is.null(page_times) || !all(c("respondent_id", "page", "first_click_seconds") %in% names(page_times))) return(NULL)
  first <- qc_numeric_input(page_times$first_click_seconds, "first_click_seconds", "Page timing")
  out <- rep(NA_real_, length(ids))
  ok <- is.finite(first) & first >= 0 & !is.na(page_times$respondent_id) & !is.na(page_times$page)
  if (!any(ok)) return(out)
  rid <- as.character(page_times$respondent_id[ok]); page <- as.character(page_times$page[ok]); first <- first[ok]
  keep <- !duplicated(paste(rid, page, sep = "\r"))
  rid <- rid[keep]; page <- page[keep]; first <- first[keep]
  if (is.null(device)) device <- rep(NA_character_, length(ids))
  dev <- as.character(device[match(rid, as.character(ids))])
  dev[is.na(dev) | !nzchar(dev)] <- "(missing)"
  page_median <- stats::ave(first, page, dev, FUN = stats::median)
  use <- page_median > 0
  if (!any(use)) return(out)
  ratio <- first[use] / page_median[use]; who <- rid[use]
  pages <- tapply(ratio, who, length)
  typical <- tapply(ratio, who, stats::median)
  typical[pages < minimum_pages] <- NA_real_
  out[] <- unname(typical[match(as.character(ids), names(typical))])
  out
}

# Median over a respondent's mouse pages of (movements / page median among mouse users).
# Returns NULL when the page table holds no mouse fields, so the check stays off.
qc_mouse_relative <- function(page_times, ids, minimum_pages = 3) {
  if (is.null(page_times) || !all(c("respondent_id", "page", "mouse_moves", "pointer") %in% names(page_times))) return(NULL)
  moves <- qc_numeric_input(page_times$mouse_moves, "mouse_moves", "Page timing")
  ok <- page_times$pointer %in% "m" & is.finite(moves) & moves >= 0 & !is.na(page_times$respondent_id) & !is.na(page_times$page)
  out <- rep(NA_real_, length(ids))
  if (!any(ok)) return(out)
  rid <- as.character(page_times$respondent_id[ok]); page <- as.character(page_times$page[ok]); moves <- moves[ok]
  key <- paste(rid, page, sep = "\r")
  first <- !duplicated(key)
  moves <- as.numeric(rowsum(moves, match(key, unique(key)), reorder = FALSE)[, 1])
  rid <- rid[first]; page <- page[first]
  page_median <- stats::ave(moves, page, FUN = stats::median)
  use <- page_median > 0
  if (!any(use)) return(out)
  ratio <- moves[use] / page_median[use]; who <- rid[use]
  pages <- tapply(ratio, who, length)
  typical <- tapply(ratio, who, stats::median)
  typical[pages < minimum_pages] <- NA_real_
  out[] <- unname(typical[match(as.character(ids), names(typical))])
  out
}

#' Compare speeder rules overall and by source
#' @param flags Timing flags, or a qc_run result.
#' @param responses Optional responses supplying source when absent from flags.
#' @param columns Column map for responses.
#' @return Tibble with source, rule, n, n_flagged and percent_flagged.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2", "case3"),
#'                 duration_seconds = c(300, 600, 660), source = "example")
#' qc_speeder_table(qc_timing(d), responses = d)
#' @export
qc_speeder_table <- function(flags, responses = NULL, columns = qc_columns()) {
  if (is.list(flags) && !is.data.frame(flags) && !is.null(flags$flags)) flags <- flags$flags
  source <- if ("source" %in% names(flags)) flags$source else if (!is.null(responses)) qc_standardise(responses, columns)$source[match(flags$respondent_id, qc_standardise(responses, columns)$respondent_id)] else rep(NA_character_, nrow(flags))
  rules <- grep("^flag_speeder_(33pct_median|48pct_median|fastest_[0-9]+(\\.[0-9]+)?pct|custom)$", names(flags), value = TRUE)
  groups <- c(list(overall = seq_len(nrow(flags))), split(seq_len(nrow(flags)), source))
  rows <- lapply(names(groups), function(g) lapply(rules, function(r) {
    ii <- groups[[g]]
    tibble::tibble(source = g, rule = r, n = length(ii), n_flagged = sum(flags[[r]][ii], na.rm = TRUE), percent_flagged = if (length(ii)) 100 * mean(flags[[r]][ii], na.rm = TRUE) else NA_real_)
  }))
  tibble::as_tibble(do.call(rbind, unlist(rows, recursive = FALSE)))
}
