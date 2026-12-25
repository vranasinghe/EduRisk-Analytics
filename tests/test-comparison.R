# Model comparison: whole inputs, the same records for every model, no test record.
root <- workspace_root()
source(file.path(root, "R/comparison_pipeline.R"))
load_comparison_modules(root, envir = globalenv())
saved <- function(path) utils::read.csv(file.path(root, "outputs", path))
page <- function(path) paste(readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
local_only <- function(path) {
  skip_if_not(file.exists(file.path(root, path)), "needs files that are only on the owner's computer")
}

example <- function(n = 600) {
  set.seed(5)
  d <- data.frame(
    a = stats::rnorm(n), b = stats::rnorm(n), c = stats::rnorm(n),
    g = sample(c("x", "y", "z"), n, TRUE), h = sample(c("p", "q", "r", "s"), n, TRUE)
  )
  d$marks <- 2 * d$a + (d$g == "z") + stats::rnorm(n, sd = 3)
  d$fail <- stats::rbinom(n, 1, stats::plogis(d$a + 1.2 * (d$g == "z") - .5))
  d
}
encoded <- function(d) {
  X <- stats::model.matrix(~ a + b + c + g + h, d)[, -1]
  list(X = X, variable = c("a", "b", "c", "g", "g", "h", "h", "h"))
}

test_that("removing whole inputs gives the same answer as R's own stepwise search", {
  d <- example()
  z <- encoded(d)
  for (k in c(2, log(nrow(d)))) {
    lm_fit <- MASS::stepAIC(stats::lm(marks ~ a + b + c + g + h, d), direction = "backward", k = k, trace = 0)
    mine <- compare_backward(z$X, d$marks, z$variable, "regression", k)
    expect_setequal(mine$inputs, attr(stats::terms(lm_fit), "term.labels"))
    glm_fit <- MASS::stepAIC(
      stats::glm(fail ~ a + b + c + g + h, stats::binomial(), d), direction = "backward", k = k, trace = 0
    )
    mine <- compare_backward(z$X, d$fail, z$variable, "classification", k)
    expect_setequal(mine$inputs, attr(stats::terms(glm_fit), "term.labels"))
  }
})

test_that("an input is kept or removed with all its categories", {
  d <- example()
  z <- encoded(d)
  kept <- compare_backward(z$X, d$marks, z$variable, "regression", 2)
  expect_true("g" %in% kept$inputs)
  expect_true(all(which(z$variable == "g") %in% kept$columns))
  expect_true(all(diff(kept$trace$criterion) < 0))
  shuffled <- compare_backward(z$X[, 8:1], d$marks, rev(z$variable), "regression", 2)
  expect_setequal(shuffled$inputs, kept$inputs)
})

test_that("squares are learned from training records only", {
  x <- data.frame(a = c(1, 2, 3, 6), b = c(0, 1, 0, 1), c = c("u", "v", "u", "v"))
  rule <- compare_square_rule(x)
  expect_identical(names(rule), "a")
  expect_equal(compare_squares(rule, data.frame(a = c(3, 5), b = 0:1, c = "u"))[, 1], c(0, 4))
  expect_equal(compare_squares(rule, data.frame(a = NA_real_, b = 0, c = "u"))[, 1], .25)
})

test_that("the range follows the spread and holds the wanted share", {
  set.seed(2)
  p <- stats::runif(20000, 20, 90)
  y <- p + stats::rnorm(20000, sd = 14 - .1 * p)
  rule <- compare_range_rule(y, p, .95)
  half <- compare_range_half(rule, c(20, 90))
  expect_gt(half[1], half[2])
  expect_equal(half, 1.96 * c(12, 5), tolerance = .05)
  expect_equal(mean(abs(y - p) <= compare_range_half(rule, p)), .95, tolerance = 1e-3)
})

test_that("category effects do not depend on the category the model compares with", {
  d <- example()
  a <- stats::lm(marks ~ a + factor(g, c("x", "y", "z")), d)
  b <- stats::lm(marks ~ a + factor(g, c("z", "y", "x")), d)
  counts <- table(d$g)
  one <- compare_category_effects(c(x = NA, y = 3, z = 4), stats::coef(a), stats::vcov(a), counts, 1.96)
  two <- compare_category_effects(c(z = NA, y = 3, x = 4), stats::coef(b), stats::vcov(b), counts, 1.96)
  expect_identical(one$compared_with, rep(names(which.max(counts)), 2))
  sorted <- function(d) data.frame(d[order(d$category), ], row.names = NULL)
  expect_equal(sorted(one), sorted(two))
})

test_that("the plan was locked before the results and has not changed", {
  z <- saved("comparison/plan_freeze.csv")
  expect_identical(unname(tools::md5sum(file.path(root, z$path))), z$md5)
  copy <- tempfile("plan")
  for (f in c(z$path, "outputs/comparison/plan_freeze.csv")) {
    dir.create(file.path(copy, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(root, f), file.path(copy, f))
  }
  expect_equal(compare_config(copy)$margin_relative, .01)
  cat("\n", file = file.path(copy, z$path[1]), append = TRUE)
  expect_error(compare_config(copy), "plan")
})

test_that("test records leave before any calculation", {
  files <- c("model_comparison", "comparison_reporting", "comparison_pipeline")
  code <- vapply(files, function(f) page(paste0("R/", f, ".R")), "")
  expect_false(any(grepl("test_vault|test_predictions|test_evaluation[.]rds|== \"test\"", code)))
  d <- data.frame(student_id = c("1", "2", "3"), exam_score = c(10, 20, 30))
  s <- data.frame(student_id = c("1", "2", "3"), partition = c("train", "validation", "test"))
  parts <- pca_development_data(d, s)
  expect_false("3" %in% unlist(lapply(parts, `[[`, "student_id")))
})

test_that("every model is judged on the same records with the rule of the plan", {
  z <- saved("comparison/model_comparison.csv")
  expect_true(all(z$validation_records == 6036))
  expect_setequal(z$model[z$kind == "regression"], c(
    "mean", "previous", "pca_5", "pca_95", "inputs_11", "full", "step_aic", "inputs_aic", "inputs_bic", "full_curved"
  ))
  expect_setequal(z$model[z$kind == "classification"], c(
    "majority", "previous", "pca_5", "pca_95", "inputs_11", "full", "inputs_aic", "inputs_bic", "bayes_4", "bayes_36"
  ))
  for (kind in c("regression", "classification")) {
    d <- z[z$kind == kind & !grepl("bayes", z$model), ]
    base <- d[d$model == "full", ]
    change <- cbind(d$cv_mean / base$cv_mean, d$validation / base$validation) - 1
    expected <- vapply(seq_len(nrow(d)), function(i) pca_verdict(change[i, 1], change[i, 2], .01), "")
    expected[d$model == "full"] <- "comparison model"
    expect_identical(d$verdict, expected)
  }
  bayes <- z[grepl("bayes", z$model), ]
  expect_equal(bayes$coefficients, c(5, 66))
  expect_true(all(is.na(bayes$cv_mean)) && all(bayes$training_records == 10000))
})

test_that("old results are repeated, not replaced", {
  z <- saved("comparison/model_comparison.csv")
  old <- saved("models/selection.csv")
  i <- match(paste(old$kind, old$configuration), paste(z$kind, z$model))
  expect_false(anyNA(i))
  expect_equal(z$cv_mean[i], old$cv_mean)
  expect_equal(z$validation[i], old$validation)
  p <- saved("pca/comparison_summary.csv")
  p <- p[p$feature_set == "primary_11" & p$variant %in% c("original", "pca_5", "pca_95"), ]
  i <- match(paste(p$kind, sub("original", "inputs_11", p$variant)), paste(z$kind, z$model))
  expect_equal(z$validation[i], p$validation)
  local_only("outputs/models/development.rds")
  checks <- saved("comparison/checks.csv")
  expect_true(all(checks$passed))
})

test_that("the chosen inputs are whole and their stability is shown", {
  z <- saved("comparison/input_choice.csv")
  expect_equal(nrow(z), 72L)
  expect_true(all(z$folds_aic %in% 0:5 & z$folds_bic %in% 0:5))
  m <- saved("comparison/model_comparison.csv")
  for (kind in c("regression", "classification")) {
    for (rule in c("aic", "bic")) {
      n <- m$inputs[m$kind == kind & m$model == paste0("inputs_", rule)]
      expect_equal(sum(z[[paste0("final_", rule)]][z$kind == kind]), n)
    }
  }
  split <- z[z$kind == "regression" & z$columns_saved_model > 0 & z$columns_saved_model < z$columns, ]
  expect_true("sleep_quality" %in% split$input)
  expect_false(any(saved("comparison/category_effects.csv")$compared_with == "..MISSING.."))
})

test_that("the turning point of a curve is found", {
  set.seed(4)
  d <- data.frame(student_id = as.character(1:400), a = stats::runif(400, 0, 60))
  x <- data.frame(a = d$a)
  rule <- compare_square_rule(x)
  data <- cbind(.outcome = 40 + d$a - .0125 * d$a^2 + stats::rnorm(400, sd = .1), x, compare_squares(rule, x))
  z <- compare_square_effects(list(fit = stats::lm(.outcome ~ ., data), rule = rule))
  expect_equal(z$turns_at, 40, tolerance = .01)
  expect_equal(z$estimate, -.0125, tolerance = .01)
})

test_that("the report and the model cards say what was decided and what is not known", {
  report <- page("reports/model_comparison.md")
  expect_match(report, "saved models stay", fixed = TRUE)
  expect_match(report, "not scored on the test records", fixed = TRUE)
  z <- saved("comparison/model_comparison.csv")
  curved <- z$validation[z$model == "full_curved"]
  for (file in c("reports/model_comparison.md", "reports/statistical_review.md")) {
    expect_match(page(file), sprintf("%.2f marks", curved), fixed = TRUE)
  }
  expect_no_match(page("reports/predictive_modelling_report.md"), "both are certain, but they are small")
  for (card in c("marks", "failure", "bayesian")) {
    text <- page(sprintf("reports/model_card_%s.md", card))
    for (part in c(
      "## Purpose", "## Do not use", "## Data", "## Results", "## Limits", "## Costs of running", "synthetic"
    )) expect_match(text, part, fixed = TRUE)
    expect_false(grepl("NA%|NaN|\\bNA\\b", text))
  }
})
