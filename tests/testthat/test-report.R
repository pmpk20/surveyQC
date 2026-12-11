options(encoding = "UTF-8")

test_that("the report's audit counts add up to its ledger", {
  s <- qc_simulate(seed = 1)
  report <- suppressMessages(qc_report(s$responses, tempfile("surveyQC-report-"), columns = qc_columns(),
    grids = s$grids, reversed = s$reversed, open_text = s$open_text, page_times = s$page_times))
  expect_true(proof_audit_reconciles(report$ledger, report$audit_counts) &&
    all(report$flags$comparison_batch_metrics == "") &&
    !any(grepl("Batch contrasts:", report$ledger$decision_explanation, fixed = TRUE)))
})

test_that("reports are never written inside a Git working tree", {
  root <- tempfile("surveyQC-destination-")
  dir.create(file.path(root, "repo", ".git"), recursive = TRUE)
  expect_error(qc_report_destination(file.path(root, "repo", "reports")), "Git working tree")
})
