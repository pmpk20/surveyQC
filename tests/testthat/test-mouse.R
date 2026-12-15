test_that("PageLog v3 fields parse and v2 logs still read", {
  d <- data.frame(ResponseId = c("a", "b"),
                  PageLog = c("1:QID1:12.0:0.0:n:2:1:3.1:84:30:2200:m:0|2:QID2:20:0:n:1:1:4:90:41:1900:m:0|",
                              "1:QID1:12:0:n:2:1:3|"))
  p <- qc_page_times_pagelog(d)
  expect_equal(p$mouse_moves, c(84L, 90L, NA))
  expect_equal(p$mouse_turns, c(30L, 41L, NA))
  expect_equal(p$pointer, c("m", "m", NA))
  expect_equal(p$untrusted_events, c(0L, 0L, NA))
  expect_equal(p$clicks, c(2L, 1L, 2L))
})

mouse_fixture <- function() {
  set.seed(4)
  ids <- c(sprintf("h%02d", 1:20), "bot1", "bot2", "phone")
  pages <- paste0("P", 1:5)
  pt <- expand.grid(respondent_id = ids, page = pages, stringsAsFactors = FALSE)
  pt$seconds <- 20
  pt$mouse_moves <- ifelse(startsWith(pt$respondent_id, "bot"), 7L, as.integer(round(stats::runif(nrow(pt), 50, 120))))
  pt$pointer <- ifelse(pt$respondent_id == "phone", "t", "m")
  pt$mouse_moves[pt$respondent_id == "phone"] <- 0L
  list(pt = pt, d = data.frame(respondent_id = ids, duration_seconds = 300))
}

test_that("mouse check flags sparse movers relative to each page and never touch users", {
  x <- mouse_fixture()
  t <- qc_timing(x$d, page_times = x$pt)
  expect_true(all(t$flag_mouse_sparse[t$respondent_id %in% c("bot1", "bot2")]))
  expect_false(any(t$flag_mouse_sparse[startsWith(t$respondent_id, "h")]))
  expect_true(is.na(t$mouse_relative_moves[t$respondent_id == "phone"]))
  expect_false(t$flag_mouse_sparse[t$respondent_id == "phone"])
})

test_that("fewest rule flags the requested share and too few pages disables the flag", {
  x <- mouse_fixture()
  t <- qc_timing(x$d, page_times = x$pt, mouse_rule = "fewest", mouse_fewest_percent = 10)
  expect_equal(sum(t$flag_mouse_sparse), ceiling(22 * 0.10))
  expect_true(all(t$flag_mouse_sparse[t$respondent_id %in% c("bot1", "bot2")]))
  t2 <- qc_timing(x$d, page_times = x$pt[x$pt$page %in% c("P1", "P2"), ])
  expect_true(all(is.na(t2$mouse_relative_moves)))
  expect_false(any(t2$flag_mouse_sparse))
})

test_that("mouse check is absent without mouse fields and counts as timing evidence", {
  x <- mouse_fixture()
  t <- qc_timing(x$d, page_times = x$pt[c("respondent_id", "page", "seconds")])
  expect_false("flag_mouse_sparse" %in% names(t))
  dec <- qc_decide(data.frame(flag_speeder_48pct_median = FALSE, flag_mouse_sparse = c(TRUE, FALSE)))
  expect_equal(dec$decision, c("review", "keep"))
  expect_true(dec$evidence_timing[1])
})

test_that("reCAPTCHA scores stored as floats are compared at two decimals", {
  d <- data.frame(respondent_id = c("a", "b"), Q_RecaptchaScore = c(0.899999976158142, 0.8))
  f <- qc_identity(d, recaptcha_min = 0.9)
  expect_equal(f$flag_recaptcha, c(FALSE, TRUE))
})

test_that("fast first click is judged against each page and device", {
  ids <- c(sprintf("h%02d", 1:20), "bot")
  pt <- expand.grid(respondent_id = ids, page = paste0("P", 1:4), stringsAsFactors = FALSE)
  pt$seconds <- 30
  set.seed(2)
  pt$first_click_seconds <- ifelse(pt$respondent_id == "bot", 1, stats::runif(nrow(pt), 6, 12))
  d <- data.frame(respondent_id = ids, duration_seconds = 300, device = "desktop")
  t <- qc_timing(d, page_times = pt)
  expect_true(t$flag_fast_first_click[t$respondent_id == "bot"])
  expect_false(any(t$flag_fast_first_click[startsWith(t$respondent_id, "h")]))
  t2 <- qc_timing(d[names(d) != "device"], page_times = pt, first_click_minimum_pages = 5)
  expect_false(any(t2$flag_fast_first_click))
  expect_true(qc_decide(data.frame(flag_fast_first_click = TRUE))$evidence_timing)
})
