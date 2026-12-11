# Auto-guessed sliders contribute only to within-grid straightlining.
qc_non_slider_grids <- function(grids) {
  only<-attr(grids,"straightlining_only")
  if(!length(only))return(grids)
  grids[!names(grids) %in% only]
}

# Convert numeric-like export values without silently losing labelled responses.
qc_numeric_input <- function(x, column, context) {
  if (is.numeric(x)) return(as.numeric(x))
  text <- trimws(as.character(x))
  text[!is.na(text) & !nzchar(text)] <- NA_character_
  value <- suppressWarnings(as.numeric(text))
  if (any(!is.na(text) & is.na(value)))
    stop(context, " column '", column, "' contains non-numeric values. Use qc_setup(labels = ..., missing_codes = ...) or explicitly recode that column before running QC.", call. = FALSE)
  value
}

#' Check grid response consistency
#'
#' Straightlining is flagged when a respondent straightlines at least
#' `straightlining_share` of the grids they answered (rounded up), and at least
#' `straightlining_grids` grids, or every supplied grid. With 3 grids this is 2
#' of 3; with 10 grids it is 5 of 10. Set `straightlining_share = 0` for the
#' fixed-count rule of v0.1.7 and earlier. IRV and longstring thresholds are sample percentiles from the build
#' specification. Reverse items are paired in order with non-reversed items;
#' both responses above the scale midpoint count as inconsistent agreement.
#' @details Use attitude/agreement batteries only. Frequency grids, mode satisfaction and change-since items can legitimately have identical answers across rows. Select grids on substantive grounds before examining flags.
#' @param responses Data frame with a canonical respondent_id column.
#' @param grids Named list of item-column vectors. The straightlining_only
#'   attribute from [qc_setup()] names inferred slider grids excluded from IRV,
#'   reverse-pair, longstring, Mahalanobis and between-respondent checks.
#' @param reversed Named list of reversed-item columns within each grid.
#' @param straightlining_grids Minimum number of straightlined grids (default 2).
#' @param straightlining_share Minimum share of answered grids that must be straightlined (default 0.5).
#' @param irv_percentile IRV quantile threshold (default 0.95).
#' @param inconsistent_pairs Minimum inconsistent reverse pairs (default 2).
#' @param longstring_percentile Longstring quantile threshold (default 0.99).
#' @param scale_range Optional two-number response scale bounds; otherwise inferred from all grid answers.
#' @return Tibble of respondent identifiers, measures and logical flags.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2", "case3"),
#'                 item_1 = c(1, 2, 3), item_2 = c(1, 3, 4), item_3 = c(1, 4, 5))
#' qc_grids(d, grids = list(attitude = c("item_1", "item_2", "item_3")))
#' @export
qc_grids <- function(responses, grids = list(), reversed = list(), straightlining_grids = 2, straightlining_share = .5, irv_percentile = .95, inconsistent_pairs = 2, longstring_percentile = .99, scale_range = NULL) {
  n <- nrow(responses)
  out <- tibble::tibble(respondent_id = responses$respondent_id, straightlining_count = integer(n), grid_irv = rep(NA_real_, n), inconsistent_pair_count = integer(n), longest_string = rep(NA_real_, n), mahalanobis_distance = rep(NA_real_, n))
  straightlining_only <- attr(grids,"straightlining_only")
  grids <- lapply(grids, intersect, names(responses))
  declared <- unique(unlist(grids, use.names = FALSE))
  numeric_values <- lapply(stats::setNames(declared, declared), function(col)
    qc_numeric_input(responses[[col]], col, "Grid"))
  grids <- grids[lengths(grids) >= 2]
  cols <- unique(unlist(grids, use.names = FALSE))
  out$flag_straightlining <- out$flag_random_responding <- out$flag_longstring <- rep(FALSE, n)
  if (!length(cols) || !n) return(out)
  grids_answered <- slider_count <- slider_answered <- integer(n)
  x <-as.data.frame(numeric_values[cols], check.names = FALSE)
  finite <- unlist(x, use.names = FALSE); finite <- finite[is.finite(finite)]
  if (!length(finite)) return(out)
  scored_grids <- if(length(straightlining_only))grids[!names(grids) %in% straightlining_only] else grids
  scored_cols <- unique(unlist(scored_grids,use.names=FALSE))
  scored_values <- unlist(x[scored_cols],use.names=FALSE)
  scored_values <- scored_values[is.finite(scored_values)]
  midpoint <- if(length(scored_values))mean(if(is.null(scale_range))range(scored_values) else scale_range) else NA_real_
  irvs <- matrix(NA_real_, n, length(grids))
  for (g in seq_along(grids)) {
    names_g <- grids[[g]]
    xx <- x[names_g]
    answered <- rowSums(!is.na(as.matrix(xx)))
    low <- do.call(pmin,c(xx,list(na.rm=TRUE)))
    high <- do.call(pmax,c(xx,list(na.rm=TRUE)))
    straight <- answered>=2 & low==high
    if(length(straightlining_only) && names(grids)[g] %in% straightlining_only) {
      # Sliders left at one position may be untouched defaults: counted separately, review only.
      slider_count <- slider_count + straight; slider_answered <- slider_answered + (answered >= 2)
      next
    }
    out$straightlining_count <- out$straightlining_count + straight
    grids_answered <- grids_answered + (answered >= 2)
    irvs[, g] <- qc_row_sd(xx)
    rev <- intersect(reversed[[names(grids)[g]]], names_g)
    normal <- setdiff(names_g, rev)
    pairs <- min(length(rev), length(normal))
    if (pairs) for (j in seq_len(pairs)) {
      inconsistent <- xx[[normal[j]]] > midpoint & xx[[rev[j]]] > midpoint
      inconsistent[is.na(inconsistent)] <- FALSE
      out$inconsistent_pair_count <- out$inconsistent_pair_count + inconsistent
    }
  }
  out$grid_irv <- rowMeans(irvs,na.rm=TRUE)
  out$grid_irv[is.nan(out$grid_irv)] <- NA_real_
  if(length(scored_cols) && length(scored_values)) {
    scored <- x[scored_cols]
    runs <- as.matrix(scored)
    # Missing items break runs; distinct placeholders within each row preserve this.
    for(j in seq_len(ncol(runs))) {
      missing <- is.na(runs[,j])
      runs[missing,j] <- max(scored_values) + j + 1
    }
    out$longest_string <- qc_row_longstring(runs)
    complete <- stats::complete.cases(scored)
    if(sum(complete)>ncol(scored))out$mahalanobis_distance[complete]<-tryCatch(as.numeric(careless::mahad(scored[complete,,drop=FALSE],plot=FALSE)),error=function(e)rep(NA_real_,sum(complete)))
  }
  threshold <- function(z, p) if (all(is.na(z))) Inf else as.numeric(stats::quantile(z, p, na.rm = TRUE))
  needed <- pmax(straightlining_grids, ceiling(straightlining_share * grids_answered - 1e-9))
  sliders <- names(grids) %in% straightlining_only
  main_grids <- sum(!sliders)
  out$flag_straightlining <- main_grids > 0 & (out$straightlining_count >= needed | out$straightlining_count == main_grids)
  if (any(sliders)) {
    slider_needed <- pmax(straightlining_grids, ceiling(straightlining_share * slider_answered - 1e-9))
    out$flag_straightlining_slider <- slider_count >= slider_needed | slider_count == sum(sliders)
  }
  out$flag_random_responding <- !is.na(out$grid_irv) & out$grid_irv > threshold(out$grid_irv, irv_percentile) & out$inconsistent_pair_count >= inconsistent_pairs
  out$flag_longstring <- !is.na(out$longest_string) & out$longest_string > threshold(out$longest_string, longstring_percentile)
  out
}
