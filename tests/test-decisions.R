# Additions of portfolio Phase 07: cost of support, every possible limit, confusion matrices, and
# the simulator on validation records.
root <- workspace_root()
source(file.path(root, "R/dashboard_pipeline.R"))
load_dashboard_modules(root, envir = globalenv())
saved <- function(name) utils::read.csv(file.path(root, "outputs/decision", paste0(name, ".csv")))
page <- function(path) paste(readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
settings <- decision_config(root)$settings
bundle <- readRDS(file.path(root, "dashboard/data/app_bundle.rds"))

test_that("at the limit an alert and no alert cost the same when support costs something", {
  for (help in c(0, 5, 20)) for (works in c(1, .5)) {
    k <- decision_cutoff(100, 15, works, help = help)
    alert <- (1 - k) * 15 + help + k * (1 - works) * 100
    expect_equal(alert, 100 * k)
  }
  expect_equal(decision_cutoff(100, 15, help = 0), 15 / 115)
})

test_that("nobody is alerted when support costs more than it can save", {
  expect_identical(decision_cutoff(100, 15, .25, help = 30), Inf)
  expect_error(decision_cutoff(100, 15, help = -1), "Cost of support")
})

test_that("support is charged for every alert, right or wrong", {
  y <- c(1, 1, 0, 0)
  alert <- c(TRUE, FALSE, TRUE, FALSE)
  expect_equal(decision_loss(y, alert, 100, 15, help = 7), c(7, 100, 22, 0))
  expect_equal(decision_loss(y, alert, 100, 15), c(0, 100, 15, 0))
})

test_that("the sweep over all limits matches a count by hand", {
  y <- c(1, 0, 1, 0, 0)
  p <- c(.9, .8, .3, .2, .1)
  z <- decision_sweep(y, p, settings)
  at <- function(k) z[abs(z$cutoff - k) < 1e-9, ]
  expect_equal(at(.5)$recall, .5)
  expect_equal(at(.5)$alert_share, .4)
  expect_equal(at(.5)$precision, .5)
  expect_equal(at(.5)$cost_per_1000, 1000 * (100 + 15) / 5)
  expect_equal(at(0)$alert_share, 1)
  expect_true(any(z$cutoff == settings$cutoff))
  expect_true(all(diff(z$recall) <= 0) && all(diff(z$alert_share) <= 0))
})

test_that("each confusion matrix counts every student once", {
  z <- saved("confusion_matrices")
  expect_equal(nrow(z), 6)
  expect_equal(z$found + z$missed + z$false_alerts + z$cleared, z$students)
  expect_setequal(z$students, c(6036, 18173, 6039))
  old <- saved("primary_policies")
  old <- old[old$source == "bayes" & old$policy == "analytic", ]
  now <- z[z$records == "unused_training" & z$limit < .5, ]
  expect_equal(c(now$found, now$missed, now$false_alerts), c(old$caught, old$missed_failures, old$false_alerts))
})

test_that("the headline figures equal the audit table", {
  z <- saved("confusion_matrices")
  shown <- function(records, column) {
    x <- z[z$records == records, ]
    round(100 * x[[column]][order(-x$limit)], 1)
  }
  expect_equal(shown("unused_training", "recall"), c(56.1, 90.2))
  expect_equal(shown("unused_training", "alert_share"), c(17.9, 44.6))
  expect_equal(shown("validation", "recall"), c(55.4, 90.7))
  expect_equal(shown("validation", "alert_share"), c(17.7, 43.3))
  expect_equal(shown("test_used_again", "recall"), c(51.4, 89.8))
  expect_equal(shown("test_used_again", "alert_share"), c(16.5, 45.0))
})

test_that("the support table contains the known case without extra costs", {
  z <- saved("support_costs")
  expect_equal(nrow(z), 20)
  one <- z[z$help == 0 & z$effectiveness == 1, ]
  v <- saved("confusion_matrices")
  v <- v[v$records == "validation", ]
  expect_equal(one$cost_kept, v$cost_per_1000[v$limit < .5])
  expect_equal(one$cost_default, v$cost_per_1000[v$limit == .5])
  expect_equal(one$cutoff, 15 / 115)
})

test_that("the simulator uses validation records only", {
  v <- saved("confusion_matrices")
  v <- v[v$records == "validation" & v$limit < .5, ]
  expect_length(bundle$scenario$risk, 6036)
  z <- app_costs(bundle, 100, 15)
  z <- z[z$rule == "chosen", ]
  expect_equal(c(z$caught, z$missed_failures, z$false_alerts), c(v$found, v$missed, v$false_alerts))
  expect_equal(sum(bundle$nearby$students), 18173)
})

test_that("the simulator charges for support in the table and in the curve", {
  free <- app_costs(bundle, 100, 15, own = .3)
  paid <- app_costs(bundle, 100, 15, own = .3, help = 10)
  expect_equal(
    paid$cost_per_1000 - free$cost_per_1000, 10 * 1000 * paid$alert_share
  )
  curve <- app_cost_curve(bundle, 100, 15, help = 10)
  expect_equal(curve$cost_per_1000[abs(curve$cutoff - .3) < 1e-9], paid$cost_per_1000[1])
  expect_equal(curve$recall[abs(curve$cutoff - .3) < 1e-9], paid$recall[1])
  expect_equal(app_costs(bundle, 100, 15, .1, help = 50)$alerts[1], 0)
})

test_that("bad support costs get a clear message and zero is allowed", {
  expect_length(app_check_costs(100, 15, 100, 100, 0), 0)
  for (bad in list(-1, NA_real_, "a", NULL, Inf)) {
    expect_match(app_check_costs(100, 15, 100, 100, bad), "Cost of support")
  }
})

test_that("the cost page works with support costs, also when nobody is alerted", {
  shiny::testServer(app_server(bundle), {
    session$setInputs(
      cost_missed = 100, cost_false = 15, cost_help = 5, works = 100, capacity = 100,
      rule = "formula", own = 13
    )
    expect_match(output$cost_table$html, "Units per 1,000 students")
    expect_match(output$cost_matrix$html, "Fails")
    session$setInputs(cost_help = 500)
    expect_match(output$cost_summary$html, "costs more than it can save")
    session$setInputs(cost_help = NA)
    expect_match(output$cost_summary$html, "Cost of support")
  })
})

test_that("the report separates the four ideas and shows all charts", {
  r <- page("reports/cost_policy_report.md")
  for (part in c(
    "## Four different things", "Estimated risk", "Alert limit", "Support policy", "Real effect",
    "not proven savings", "## Which records and which model", "## Confusion matrices",
    "## If support itself costs something"
  )) expect_match(r, part, fixed = TRUE)
  for (f in c(
    "recall_by_limit", "alerts_by_limit", "cost_by_limit", "precision_recall", "confusion_matrices",
    "support_costs"
  )) {
    expect_match(r, paste0("figures/", f, ".png"), fixed = TRUE)
    expect_true(file.exists(file.path(root, "outputs/decision/figures", paste0(f, ".png"))))
  }
  expect_false(grepl("\\bNA\\b|NaN", r))
})

test_that("the second calculation covers the alert decisions", {
  z <- utils::read.csv(file.path(root, "outputs/review/independent_check.csv"))
  expect_gt(sum(z$area == "decisions"), 40L)
  expect_true(all(as.logical(z$agrees[z$area == "decisions"])))
})
