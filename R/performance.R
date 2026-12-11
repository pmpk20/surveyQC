#' @useDynLib surveyQC, .registration=TRUE
#' @noRd
NULL

# Grouped numeric medians without one interpreted function call per respondent.
qc_group_median <- function(x, group, size) {
  out <- rep(NA_real_,size)
  ok <- !is.na(x) & !is.na(group)
  if(!any(ok)) return(out)
  x <- x[ok]; group <- group[ok]
  ord <- order(group,x)
  x <- x[ord]
  counts <- tabulate(group,nbins=size)
  starts <- cumsum(counts)-counts
  have <- which(counts>0)
  lower <- starts[have]+(counts[have]+1L)%/%2L
  upper <- starts[have]+counts[have]%/%2L+1L
  out[have] <- rowMeans(cbind(x[lower],x[upper]))
  out
}

qc_group_varies <- function(x, group, size) {
  result <- rep(FALSE,size)
  ord <- order(group,x)
  group <- group[ord];x <- x[ord]
  first <- !duplicated(group);last <- !duplicated(group,fromLast=TRUE)
  result[group[first]] <- x[first]!=x[last]
  result
}

# Row standard deviations (as careless::irv, i.e. apply(x, 1, sd, na.rm = TRUE)), vectorised.
qc_row_sd <- function(x) {
  m <- as.matrix(x); storage.mode(m) <- "double"
  ok <- !is.na(m); k <- rowSums(ok)
  mu <- rowSums(m, na.rm = TRUE) / k
  dev <- (m - mu)^2; dev[!ok] <- 0
  out <- sqrt(rowSums(dev) / (k - 1))
  out[k < 2] <- NA_real_
  out
}

# Longest run of identical values per row (as careless::longstring), vectorised over rows.
qc_row_longstring <- function(m) {
  n <- nrow(m); p <- ncol(m)
  if (!p) return(rep(NA_real_, n))
  best <- cur <- rep(1, n)
  if (p > 1) for (j in 2:p) {
    same <- m[, j] == m[, j - 1]; same[is.na(same)] <- FALSE
    cur <- cur * same + 1
    best <- pmax(best, cur)
  }
  best
}
