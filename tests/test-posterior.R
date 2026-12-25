# Additions of portfolio Phase 06: scaling check, posterior distributions, prior sensitivity.
root <- workspace_root()
source(file.path(root, "R/bayesian_pipeline.R"))
load_bayesian_modules(root, envir = globalenv())
saved <- function(path) utils::read.csv(file.path(root, "outputs", path))
page <- function(path) paste(readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

made_up_draws <- function(centre, sd = .1, n = 1000) {
  set.seed(9)
  z <- vapply(centre, function(m) stats::rnorm(2 * n, m, sd), numeric(2 * n))
  array(z, c(n, 2, length(centre)), list(NULL, NULL, c("(Intercept)", "a", "b")))
}

test_that("without scaling the input with the largest spread takes over the first component", {
  set.seed(1)
  x <- cbind(big = stats::rnorm(500, sd = 50), a = stats::rnorm(500), b = stats::rnorm(500))
  z <- pca_scaling_check(x)
  expect_identical(z$scaled, c(FALSE, TRUE))
  expect_identical(z$strongest_input[1], "big")
  expect_gt(z$share_of_strongest[1], .99)
  expect_gt(z$pc1_percent[1], 99)
  expect_lt(z$pc1_percent[2], 45)
})

test_that("a saved transformation treats each new record alone and never learns from it", {
  set.seed(2)
  known <- c("previous_exam_score", "attendance_percentage", "study_hours_per_day")
  d <- data.frame(
    student_id = sprintf("s%03d", 1:200),
    previous_exam_score = stats::runif(200, 40, 95),
    attendance_percentage = stats::runif(200, 60, 100),
    study_hours_per_day = stats::runif(200, 1, 8)
  )
  object <- pca_fit(d[1:150, ], known, d$student_id[1:150])
  new <- d[151:200, ]
  new$attendance_percentage[1] <- NA
  all_at_once <- pca_transform(object, new)
  one_by_one <- do.call(rbind, lapply(1:50, function(i) pca_transform(object, new[i, ])))
  expect_equal(one_by_one, all_at_once, ignore_attr = TRUE)
  filled <- new[1, ]
  filled$attendance_percentage <- stats::median(d$attendance_percentage[1:150])
  expect_equal(pca_transform(object, filled), all_at_once[1, , drop = FALSE], ignore_attr = TRUE)
})

test_that("the reach of a prior is stated as odds", {
  expect_equal(bayes_prior_reach(c(.5, 2.5)), exp(stats::qnorm(.975) * c(.5, 2.5)))
  expect_equal(round(bayes_prior_reach(2.5)), 134)
})

test_that("posterior tables show the mean, the interval and the shift between priors", {
  fits <- list(
    "core_4 weak" = list(draws = made_up_draws(c(0, 1, -1))),
    "core_4 tight" = list(draws = made_up_draws(c(0, .8, -1)))
  )
  z <- bayes_posterior_summary(fits, .95)
  a <- z[z$term == "a", ]
  expect_equal(a$mean, c(1, .8), tolerance = .02)
  expect_equal(a$high - a$low, rep(2 * 1.96 * .1, 2), tolerance = .06)
  expect_equal(a$shift_from_weak[1], 0)
  expect_equal(a$shift_from_weak[2], -2, tolerance = .1)
})

test_that("example students are the ones nearest to the wanted risks", {
  X <- cbind(a = seq(-4, 4, by = .5), b = 0)
  z <- bayes_example_risks(made_up_draws(c(0, 1, 0), sd = .01), X, c(.05, .5))
  expect_identical(levels(z$student), c("Student A", "Student B"))
  middle <- tapply(z$risk, z$student, mean)
  expect_equal(unname(middle["Student B"]), .5, tolerance = .01)
  expect_equal(unname(middle["Student A"]), stats::plogis(-3), tolerance = .01)
})

test_that("a risk range counts as undecided only when the limit lies inside it", {
  p <- data.frame(low = c(.05, .10, .20), high = c(.12, .20, .30))
  expect_equal(bayes_undecided_share(p, .13), 1 / 3)
})

test_that("saved posterior tables cover all six fits and match the earlier table", {
  z <- saved("bayesian/posterior_summary.csv")
  expect_equal(nrow(z), 3 * (6 + 67))
  one <- z[z$predictors == "core_4" & z$prior == "weak", ]
  old <- saved("bayesian/coefficients.csv")
  expect_equal(one$mean, old$bayes_mean)
  expect_equal(one$low, old$bayes_low)
  examples <- saved("bayesian/example_risks.csv")
  expect_false("student_id" %in% names(examples))
  expect_true(all(examples$low < examples$mean & examples$mean < examples$high))
})

test_that("the two legends of the posterior chart have a fixed order", {
  k <- utils::read.csv(file.path(root, "outputs/bayesian/coefficients.csv"), stringsAsFactors = FALSE)
  X <- matrix(rnorm(3 * nrow(k)), 3, dimnames = list(NULL, k$term))
  fits <- list("core_4 weak" = readRDS(file.path(root, "outputs/bayesian/fits/core_4_weak.rds")))
  legends <- bayes_posterior_figure(fits, k, X)$guides$guides
  expect_equal(c(legends$fill$params$order, legends$colour$params$order), c(1, 2))
})

test_that("the reports explain scaling, priors and both kinds of interval", {
  pca <- page("reports/pca_report.md")
  scaling <- saved("pca/scaling_check.csv")
  expect_match(pca, "## Why the inputs are scaled", fixed = TRUE)
  expect_match(pca, sprintf("%.1f%%", 100 * scaling$share_of_strongest[1]), fixed = TRUE)
  bayes <- page("reports/bayesian_report.md")
  for (part in c(
    "## Why these priors", "## Credible and confidence intervals", "figures/posterior.png",
    "figures/student_risk.png", "not better predictions"
  )) expect_match(bayes, part, fixed = TRUE)
  expect_false(grepl("\\bNA\\b|NaN", bayes))
  for (f in c("posterior", "student_risk")) {
    expect_true(file.exists(file.path(root, "outputs/bayesian/figures", paste0(f, ".png"))))
  }
})

test_that("the second calculation covers components and the Bayesian model", {
  z <- saved("review/independent_check.csv")
  for (area in c("components", "Bayesian model")) {
    expect_gt(sum(z$area == area), 20L)
    expect_true(all(as.logical(z$agrees[z$area == area])))
  }
})
