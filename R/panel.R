#' Compute response-probability weights and optional raking
#' @param probability Numeric response probabilities in (0, 1].
#' @param respondent_id Respondent identifiers, default row numbers.
#' @param trim Lower and upper trimming quantiles; default first and ninety-ninth percentiles.
#' @param data Optional data frame for raking variables, aligned to probability.
#' @param sample_margins,population_margins Optional lists passed to survey::rake.
#' @return List with a weights tibble and a summary tibble containing Kish design effect and effective sample size.
#' @examples
#' qc_weights(c(0.5, 0.8, 1))$summary
#' @export
qc_weights <- function(probability, respondent_id = seq_along(probability),
                       trim = c(.01, .99), data = NULL,
                       sample_margins = NULL, population_margins = NULL) {
  if (!is.numeric(probability) || !length(probability) || anyNA(probability) ||
      any(!is.finite(probability) | probability <= 0 | probability > 1))
    stop("probability must contain finite response probabilities in (0, 1].")
  if (length(respondent_id) != length(probability)) stop("respondent_id must align with probability.")
  if (length(trim) != 2L || anyNA(trim) || any(trim < 0 | trim > 1) || trim[1] > trim[2]) stop("trim must contain two ordered quantiles in [0, 1].")
  weight <- 1 / probability
  limits <- stats::quantile(weight, trim, names = FALSE)
  weight <- pmin(pmax(weight, limits[1]), limits[2])
  weight <- weight / mean(weight)
  if (!is.null(sample_margins) || !is.null(population_margins)) {
    if (is.null(data) || nrow(data) != length(weight) || is.null(sample_margins) || is.null(population_margins))
      stop("Raking requires aligned data and both sample_margins and population_margins.")
    data <- as.data.frame(data)
    data$.qc_weight <- weight
    design <- survey::svydesign(ids = ~1, weights = ~.qc_weight, data = data)
    design <- survey::rake(design, sample.margins = sample_margins, population.margins = population_margins)
    weight <- as.numeric(stats::weights(design))
    weight <- weight / mean(weight)
  }
  effect <- mean(weight^2) / mean(weight)^2
  list(weights = tibble::tibble(respondent_id = respondent_id, response_probability = probability, weight = weight),
       summary = tibble::tibble(kish_design_effect = effect, effective_sample_size = length(weight) / effect))
}
