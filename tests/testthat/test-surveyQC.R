options(encoding = "UTF-8")

test_that("simulated bots are removed and genuine respondents are mostly kept", {
  s <- qc_simulate(seed = 1, difficulty = "realistic")
  f <- qc_run(s$responses, columns = qc_columns(), grids = s$grids, reversed = s$reversed,
              open_text = s$open_text, page_times = s$page_times)$flags
  share <- function(type, decisions) mean(f$decision[f$true_type == type] %in% decisions)
  planted <- c("speeder", "straightliner", "random", "duplicate_text", "junk_text")

  expect_gte(share("bot", "remove"), .8)
  expect_gte(min(sapply(planted, share, decisions = c("review", "remove"))), .6)
  expect_lte(share("genuine", "remove"), .05)
  expect_lte(share("genuine", "review"), .15)
})

test_that("one kind of evidence means review, two kinds mean removal, weak signals alone keep", {
  expect_equal(qc_decide(data.frame(flag_speeder_48pct_median = TRUE))$decision, "review")
  expect_equal(qc_decide(data.frame(flag_speeder_48pct_median = TRUE, flag_straightlining = TRUE))$decision, "remove")
  expect_equal(qc_decide(data.frame(flag_night_start = TRUE, flag_ai_style = TRUE, flag_shared_ip = TRUE))$decision, "keep")
})

test_that("an IP column holding one anonymised value is ignored", {
  masked <- data.frame(respondent_id = 1:4, ip_address = "masked")
  expect_false(any(suppressMessages(qc_identity(masked))$flag_shared_ip))
})

test_that("compiled patterning matches a plain R version", {
  reference <- function(x, agreement = .95, min_shared = 20) {
    count <- integer(nrow(x))
    for (i in seq_len(nrow(x) - 1L)) for (j in seq.int(i + 1L, nrow(x))) {
      shared <- !is.na(x[i, ]) & !is.na(x[j, ])
      if (sum(shared) >= min_shared && mean(x[i, shared] == x[j, shared]) >= agreement) count[c(i, j)] <- count[c(i, j)] + 1L
    }
    count
  }
  s <- qc_simulate(n = 50, seed = 4); d <- s$responses; cols <- unlist(s$grids, use.names = FALSE)
  d[2, cols] <- d[1, cols]; d[3, cols] <- d[1, cols]; d[3, cols[1]] <- NA
  expect_identical(qc_patterning(d, s$grids)$matching_response_count, reference(as.matrix(d[cols])))
})
