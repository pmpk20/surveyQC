options(encoding = "UTF-8")

test_that("setup from a Qualtrics export and QSF gives the same decisions as manual preparation", {
  skip_if_not_installed("surveyBurden")
  x <- setup_fixture(); s <- x$sim
  cfg <- suppressMessages(qc_setup(x$export, qsf = x$qsf))
  manual <- qc_run(s$responses, columns = qc_columns(), grids = s$grids, reversed = s$reversed,
                   open_text = s$open_text, page_times = s$page_times)
  expect_identical(qc_run(cfg)$flags$decision, manual$flags$decision)
  # Text-entry forms, numbers, hidden, script and contact fields are never proposed as open text.
  expect_true(all(c("flights", "LOOP_COUNTER", "other_text", "VRN_List", "numeric_essay",
                    "validated_number", "hidden_text", "likelihood") %in% cfg$proposal$column))
})

test_that("agreement labels become a numeric grid", {
  d <- data.frame(respondent_id = letters[1:5])
  for (item in paste0("Q12_", 1:3)) d[[item]] <- c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree")
  cfg <- suppressMessages(qc_setup(d))
  expect_equal(list(cfg$grids, cfg$responses$Q12_1), list(list(Q12 = paste0("Q12_", 1:3)), as.numeric(1:5)))
})

test_that("unfinished responses are excluded unless asked for", {
  d <- data.frame(respondent_id = 1:3, finished = c("TRUE", "FALSE", NA))
  expect_equal(c(nrow(suppressMessages(qc_setup(d))$responses),
                 nrow(suppressMessages(qc_setup(d, include_unfinished = TRUE))$responses)), c(2, 3))
})

test_that("a Qualtrics Excel export loses its header rows and keeps leading zeros", {
  skip_if_not_installed("readxl")
  excel <- suppressMessages(qc_setup(test_path("fixtures", "synthetic.xlsx")))
  expect_equal(list(as.character(excel$responses$ResponseId), excel$metadata_rows_removed), list(c("001", "003"), 2L))
})

test_that("SurveyEngine display and submit times become page seconds", {
  se <- data.frame(RID = c("001", "002"), PAGE_DISPLAY_1 = c("0", "0"), PAGE_SUBMIT_1 = c("10", "20"),
                   PAGE_DISPLAY_2 = c("10", "20"), PAGE_SUBMIT_2 = c("30", "15"))  # 002 submits before display: missing
  expect_identical(suppressMessages(qc_page_times_surveyengine(se))$seconds, c(10, 20, 20, NA))
})

test_that("grid guessing skips counts and quizzes, groups ItemN names and keeps sliders for review only", {
  n <- 100
  d <- data.frame(respondent_id = paste0("synthetic-", 1:n))
  for (j in 1:4) {
    d[[paste0("count_", j)]] <- c(rep(0, 80), rep(1:4, 5))                  # mostly zero: counts
    d[[paste0("Quiz_", j)]] <- rep(1:5, n / 5)                              # knowledge quiz
    d[[paste0("Battery_Item", j, "_Relaxed")]] <- rep(1:5, n / 5)           # ItemN_<word> names
    d[[paste0("slider_", j)]] <- c(50, ((2:n) * 7 + j) %% 101)              # 0-100 slider; row 1 all 50
  }
  cfg <- suppressMessages(qc_setup(d))
  flags <- qc_run(cfg, patterning = list(min_shared = 4))$flags
  expect_equal(list(names(cfg$grids), flags$decision[1]), list(c("Battery", "slider"), "review"))
})

test_that("night starts use the respondents' time zone, and are off when it is unknown", {
  night <- data.frame(respondent_id = c("a", "b"), start_time = c("2026-01-01 03:30:00", "2026-01-01 14:00:00"))
  local_hour <- function(...) suppressMessages(qc_setup(night, ...))$responses$local_start_hour
  expect_equal(list(local_hour(), local_hour(time_zone = "America/New_York", export_time_zone = "UTC")),
               list(c(NA_integer_, NA_integer_), c(22L, 9L)))
})

test_that("short sign-offs are not duplicate text, but repeated real answers are", {
  closing <- data.frame(respondent_id = 1:4, comment = c("i have no further comments", "I have no further comments.",
                                                         "the bus was late again today", "the bus was late again today"))
  expect_equal(qc_text(closing, open_text = "comment")$flag_duplicate_text, c(FALSE, FALSE, TRUE, TRUE))
})

test_that("unmapped text in a grid stops with a pointer to qc_setup()", {
  d <- data.frame(respondent_id = 1:2, g_1 = c("1", "unmapped answer"), g_2 = c("1", "2"))
  expect_error(qc_grids(d, list(g = c("g_1", "g_2"))), "g_1.*qc_setup")
})
