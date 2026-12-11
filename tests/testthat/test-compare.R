test_that("only a pair that overlaps in time and shares wording goes to review", {
  s <- comparison_fixture()
  s$data$device_key[4:5] <- "paired-device"            # overlap and shared phrase: review
  s$data$device_key[6:7] <- "nonoverlapping-pair"      # shared phrase, hours apart: keep
  s$data$start_time[7] <- s$data$start_time[6] + 4 * 3600
  s$data$comment <- paste("unique response words", 1:60, "different ending", 1:60)
  s$data$comment[c(1, 3)] <- "too expensive to use these services"
  s$data$comment[c(4, 5)] <- "remote journeys need more evening connections"
  s$data$comment[c(6, 7)] <- "reliable afternoon trains connect rural villages"
  evidence <- qc_compare(s$data, batch = NULL, match_on = "device_key", open_text = "comment")
  expect_equal(qc_decide(evidence$flags)$decision[1:7], c("keep", "keep", "keep", "review", "review", "keep", "keep"))
})

test_that("an unusual batch is context and never a removal vote", {
  s <- comparison_fixture(); d <- s$data
  d[["MetaInfo_Operating System"]] <- c(rep("Windows", 20), rep(c("Android", "iOS"), 20))
  d$start_time[21:60] <- as.POSIXct("2026-01-03", tz = "UTC") + (1:40) * 86400
  flags <- qc_compare(d, grids = s$grids, match_on = NULL)$flags
  flags$flag_speeder_48pct_median <- TRUE
  expect_false(any(qc_decide(flags)$decision == "remove"))
})

test_that("cross-wave checks compare only explicitly linked respondents", {
  d <- comparison_fixture()$data; d$birth_year <- 1981
  previous <- data.frame(respondent_id = "prior-1", birth_year = 1980)
  links <- data.frame(respondent_id = d$respondent_id[1], previous_id = "prior-1")
  waves <- qc_compare(d, batch = NULL, match_on = NULL, previous = previous, links = links, stable = c(birth_year = "birth_year"))
  expect_equal(which(waves$flags$flag_context_wave), 1L)
})
