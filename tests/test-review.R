# Statistical review: every published number has a source, and strong claims are not made.
root <- workspace_root()
public <- public_files(root)
source(file.path(root, "R/review_pipeline.R"))
page <- function(path) paste(readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8"), collapse = " ")
saved <- function(path) utils::read.csv(file.path(root, "outputs", path))

test_that("errors are summarised by band of the estimated mark", {
  d <- data.frame(estimate = c(35, 45, 45, 95), actual = c(30, 50, 40, 80))
  z <- review_bands(d$actual, data.frame(estimate = d$estimate, lower = d$estimate - 6, upper = d$estimate + 6))
  expect_identical(z$records, c(0L, 1L, 2L, 0L, 0L, 0L, 0L, 1L))
  expect_equal(z$average_error[c(2, 3, 8)], c(-5, 0, -15))
  expect_equal(z$inside_range[c(2, 3, 8)], c(1, 1, 0))
  expect_true(all(is.na(z$average_error[z$records == 0])))
})

test_that("the size of a missed curve is measured, not only tested", {
  x <- seq(-1, 1, length.out = 200)
  e <- rep(c(-.1, .1), 100)
  expect_lt(review_curve_gain(stats::lm(y ~ x, data.frame(x = x, y = x + e))), 1e-3)
  expect_gt(review_curve_gain(stats::lm(y ~ x, data.frame(x = x, y = x + x^2 + e))), .1)
})

test_that("overlap of whole variables does not depend on the reference category", {
  set.seed(1)
  g <- sample(c("a", "b", "c"), 300, TRUE)
  x <- stats::rnorm(300) + (g == "b")
  w <- x + stats::rnorm(300)
  build <- function(levels) stats::model.matrix(~ x + w + factor(g, levels))[, -1]
  variable <- c("x", "w", "g", "g")
  one <- review_overlap(build(c("a", "b", "c")), variable)
  expect_equal(one, review_overlap(build(c("c", "a", "b")), variable))
  plain <- 1 / (1 - summary(stats::lm(x ~ w + g))$r.squared)
  expect_equal(one$gvif[one$variable == "x"], plain)
  expect_identical(one$columns[one$variable == "g"], 2L)
})

test_that("every claim finds exactly one saved value and still shows it", {
  claims <- review_claims(root)
  expect_gt(nrow(claims), 35L)
  expect_identical(claims$id[claims$found != claims$shown], character())
  expect_equal(anyDuplicated(claims$id), 0L)
  expect_true(all(claims$file %in% public))
  expect_true(all(nzchar(claims$basis) & nzchar(claims$limit)))
  expect_false(any(grepl("[{}]", claims$text)))
})

test_that("a claim without a clear source or with an old value is noticed", {
  copy <- tempfile("claims")
  dir.create(file.path(copy, "config"), recursive = TRUE)
  dir.create(file.path(copy, "outputs"))
  utils::write.csv(data.frame(model = c("a", "b", "b"), rmse = c(9.456, 1, 2)), file.path(copy, "outputs/t.csv"), row.names = FALSE)
  claim <- function(filter, column = "rmse", shown = "9.46") {
    utils::write.csv(
      data.frame(
        id = "x", topic = "t", claim = "Error {1} marks", file = "outputs/t.csv", filter = filter,
        column = column, scale = 1, digits = 2, shown = shown, basis = "b", limit = "l"
      ),
      file.path(copy, "config/claims.csv"),
      row.names = FALSE
    )
    review_claims(copy)
  }
  good <- claim("model=a")
  expect_identical(good$text, "Error 9.46 marks")
  expect_identical(good$found, good$shown)
  expect_false(claim("model=a", shown = "9.40")$found == "9.40")
  expect_error(claim("model=b"), "x")
  expect_error(claim("model=c"), "x")
  expect_error(claim("model=a", column = "mae"), "x")
})

test_that("the claims cover what the review has to check", {
  claims <- review_claims(root)
  used <- paste(claims$column, claims$filter, collapse = "|")
  for (column in c(
    "rows", "duplicate_rows", "missing_cells", "fail_pct", "rmse", "mae", "r2", "adjusted",
    "pi_coverage", "roc_auc", "pr_auc_average_precision", "accuracy", "balanced_accuracy",
    "fail_precision", "fail_recall", "specificity", "fail_f1", "slope", "brier", "fn"
  )) expect_match(used, column, fixed = TRUE)
})

test_that("the review tables agree with the saved test results", {
  s <- saved("review/test_summary.csv")
  r <- saved("inference/statistical_inference_results.csv")
  r <- r[r$scenario == "available_case" & r$scope == "primary", ]
  expect_equal(nrow(s), nrow(r))
  expect_identical(s$clear, r$p_holm_family < .05)
  n <- saved("review/test_counts.csv")
  expect_equal(n$clear, sum(s$clear))
  expect_equal(n$lost_by_correction, sum(r$p_value < .05 & r$p_holm_family >= .05))
  expect_equal(n$changed_by_other_checks, sum(s$other_checks_agree < s$other_checks))
})

test_that("the second calculation agrees and belongs to the current results", {
  z <- saved("review/independent_check.csv")
  expect_true(all(as.logical(z$agrees)))
  expect_setequal(z$area, c("data", "tests", "linear model", "failure model", "comparison",
    "components", "Bayesian model", "decisions", "groups"))
  expect_gt(nrow(z), 500L)
  now <- function(area, quantity) z$reported[z$area == area & z$quantity == quantity]
  m <- saved("models/test_regression.csv")
  k <- saved("models/test_classification.csv")
  expect_equal(now("linear model", "test rmse"), m$rmse[m$configuration == "selected"])
  expect_equal(now("failure model", "test roc_auc"), k$roc_auc[k$configuration == "selected"])
  r <- saved("inference/statistical_inference_results.csv")
  r <- r[r$scenario == "available_case" & r$scope == "primary", ]
  expect_equal(z$reported[match(paste0(r$id, " ", r$term, ": p_value"), z$quantity)], r$p_value)
})

test_that("the data card gives the real share of unlikely ages", {
  card <- page("docs/data_card.md")
  s <- saved("data_quality/suspicious_values.csv")$n
  expect_match(card, format(s[1], big.mark = ","), fixed = TRUE)
  expect_match(card, sprintf("%.0f%%", 100 * s[1] / 40248), fixed = TRUE)
  expect_match(card, sprintf("%.0f%%", 100 * s[2] / 40248), fixed = TRUE)
})

test_that("each use of the test records is written down", {
  history <- page("docs/test_set_history.md")
  for (part in c("first coursework script", "scored once", "a second time", "Phase 04", "new records")) {
    expect_match(history, part, fixed = TRUE)
  }
  day <- function(x) trimws(format(as.Date(substr(x, 1, 10)), "%e %B %Y"))
  first <- readRDS(file.path(root, "outputs/models/evaluation_receipt.rds"))$started_utc
  expect_match(history, paste0("Models step, ", day(first)), fixed = TRUE)
  second <- saved("decision/reused_test_receipt.csv")$scored_utc
  expect_match(history, paste0("Alert limits, ", day(second)), fixed = TRUE)
  code <- public[grepl("^(R|scripts|dashboard)/.*[.]R$", public)]
  reads <- "test_vault|test_predictions|test_evaluation[.]rds"
  users <- code[vapply(code, function(f) grepl(reads, page(f)), NA)]
  expect_match(history, "Portfolio Phase 10", fixed = TRUE)
  expect_setequal(users, c(
    "R/predictive_pipeline.R", "R/decision_pipeline.R", "R/predictive_reporting.R",
    "R/rebuild_models.R", "R/run_steps.R"
  ))
  # The rebuild may write the test records to their file, but it must not predict for them.
  rebuild <- page("R/rebuild_models.R")
  expect_equal(lengths(regmatches(rebuild, gregexpr("== \"test\"", rebuild))), 1L)
  expect_no_match(rebuild, "predict_|p4_predict|_metrics\\(|release_test")
})

test_that("strong claims appear only where they are denied", {
  claim <- paste0(
    "(zero|no) overfitting|no generali[sz]ation risk|guarantee[ds]?|proven (cause|effect|saving)",
    "|(proves?|causes?) (better|higher|lower) (marks|scores)|real savings?|will save"
  )
  denied <- "\\b(no|not|never|cannot|nothing|nobody|without|neither|avoid)\\b"
  bad <- function(text) {
    s <- unlist(strsplit(text, "(?<=[.!?;])\\s+", perl = TRUE))
    s <- s[grepl(claim, s, ignore.case = TRUE)]
    s[!grepl(denied, gsub(claim, "", s, ignore.case = TRUE), ignore.case = TRUE)]
  }
  expect_length(bad("The model has zero overfitting. Support will save money."), 2L)
  expect_length(bad("This does not show that there is zero overfitting."), 0L)
  pages <- public[grepl("[.]md$|^dashboard/modules/.*[.]R$", public) & !grepl("PROTOCOL", public)]
  hits <- unlist(lapply(pages, function(f) if (length(bad(page(f)))) paste(f, bad(page(f)))))
  expect_identical(as.character(hits), character())
})

test_that("equal estimates stay in one band although their last digit differs", {
  source(file.path(root, "R/04_statistical_inference.R"), local = TRUE)
  same <- rep(60, 40) + rep(c(0, 7e-15), 20)
  band <- inf_fitted_bands(c(50 + 1:30 / 10, same, 70 + 1:30 / 10))
  expect_length(unique(band[31:70]), 1L)
  expect_false(anyNA(band))
  # The same at a place where rounding would send the two values in different directions.
  edge <- 60.40082865515 + rep(c(-1e-13, 1e-13), 50)
  tied <- inf_fitted_bands(c(50 + 1:30 / 10, edge, 70 + 1:30 / 10))
  expect_length(unique(tied[31:130]), 1L)
  spread <- inf_fitted_bands(seq(0, 1, length.out = 1000))
  expect_identical(as.integer(table(spread)), rep(100L, 10))
})
