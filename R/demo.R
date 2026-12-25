# A small run of the main steps with invented records, for a copy without the raw data. The records
# are drawn from the simple rules below, not copied from or fitted to the project data. The results
# show that the code works and nothing else.
DEMO_LABEL <- "DEMONSTRATION DATA"
DEMO_FOLDER <- "outputs/demo"

load_demo_modules <- function(root, envir = parent.frame()) {
  load_phase1_modules(root, envir = envir)
  for (f in c(
    "04_statistical_inference.R", "predictive_contract.R", "predictive_preprocessing.R",
    "predictive_metrics.R", "predictive_models.R"
  )) {
    sys.source(file.path(root, "R", f), envir = envir)
  }
}

demo_records <- function(n = 3000L, seed = 1L) {
  p4_seed(seed, function() {
    contract <- data_contract()
    draw <- function(i) {
      rule <- contract[i, ]
      if (nzchar(rule$categories)) {
        return(sample(strsplit(rule$categories, "|", fixed = TRUE)[[1]], n, replace = TRUE))
      }
      if (rule$expected_type == "character") return(sprintf("STU_9%05d", seq_len(n)))
      low <- rule$minimum
      high <- if (is.finite(rule$maximum)) rule$maximum else 15
      if (rule$expected_type == "integer") return(sample(seq(low, high), n, replace = TRUE))
      # Values near the middle of the allowed range are more common.
      round(low + (high - low) * stats::rbeta(n, 3, 3), 1)
    }
    d <- stats::setNames(lapply(seq_len(nrow(contract)), draw), contract$variable)
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    # The invented rule for the mark.
    level <- c(Easy = 6, Medium = 0, Hard = -6)[d$exam_difficulty]
    mark <- 61 + .5 * (d$previous_exam_score - 65) + 1.5 * (d$study_hours_per_day - 6) +
      .3 * (d$exam_preparation_days - 15) + unname(level) + stats::rnorm(n, 0, 8)
    d$exam_score <- round(pmin(pmax(mark, 0), 100), 1)
    d$questions_correct <- pmin(as.integer(round(d$exam_score)), d$questions_attempted)
    d$pass_status <- ifelse(d$exam_score >= 50, "Pass", "Fail")
    d$performance_grade <- as.character(
      cut(d$exam_score, c(-Inf, 50, 65, 75, 85, Inf), c("F", "D", "C", "B", "A"), right = FALSE)
    )
    d$performance_level <- as.character(
      cut(d$exam_score, c(-Inf, 60, 80, Inf), c("Low", "Medium", "High"), right = FALSE)
    )
    for (v in contract$variable[contract$missing_allowed]) d[[v]][stats::runif(n) < .04] <- NA
    d
  })
}

run_demo <- function(root) {
  records <- demo_records()
  stop_for_issues(validate_data(records))
  cohort <- filter_undergraduates(records)
  split <- p4_split(cohort)
  training <- cohort[split$partition == "train", ]
  test <- cohort[split$partition == "test", ]
  contract <- predictive_contract()
  inputs <- contract$variable[contract$retrospective_eligible]
  score <- function(model, mark, fail) {
    fit <- function(kind, name) p4_fit_candidate(training, inputs, kind, name)
    guess <- function(m) p4_predict(m, test[, m$recipe$predictors, drop = FALSE])
    risk <- guess(fit("classification", fail))
    list(
      risk = risk,
      row = data.frame(
        data = DEMO_LABEL, model = model, test_records = nrow(test),
        as.list(p4_regression_metrics(test$exam_score, guess(fit("regression", mark)))[c("rmse", "r2")]),
        as.list(p4_classification_metrics(test$pass_status, risk)[c("roc_auc", "brier")])
      )
    )
  }
  simple <- score("average only", "mean", "majority")
  all <- score("all inputs", "full", "full")
  results <- rbind(simple$row, all$row)
  failed <- test$pass_status == "Fail"
  alerts <- do.call(rbind, lapply(c(15 / 115, .5), function(limit) {
    alert <- all$risk >= limit
    data.frame(
      data = DEMO_LABEL, alert_limit = round(limit, 3), alerts = sum(alert),
      failing_found = sum(alert & failed), failing_missed = sum(!alert & failed),
      false_alerts = sum(alert & !failed),
      cost_units = 100 * sum(!alert & failed) + 15 * sum(alert & !failed)
    )
  }))
  out <- file.path(root, DEMO_FOLDER)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write_table(cbind(data = DEMO_LABEL, records), file.path(out, "demo_records.csv"))
  write_table(results, file.path(out, "demo_results.csv"))
  write_table(alerts, file.path(out, "demo_alerts.csv"))
  writeLines(
    c(
      paste("#", DEMO_LABEL), "",
      paste(
        "These files show that the code runs. They are not the results of this project: the",
        "records were invented by R/demo.R with its own simple rules."
      ), "",
      sprintf(
        "%s records, %s of them undergraduates; %s for fitting and %s for testing.", nrow(records),
        nrow(cohort), nrow(training), nrow(test)
      ), "",
      "- `demo_records.csv`: the invented records",
      "- `demo_results.csv`: two simple and two full models on the demo test records",
      "- `demo_alerts.csv`: alerts at two limits; costs are made-up units", "",
      "The real results are in `reports/` and in the app."
    ),
    file.path(out, "README.md")
  )
  list(results = results, alerts = alerts)
}
