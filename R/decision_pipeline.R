# Phase 9 orchestration: choose cut-offs on validation, lock them, then score. Smoke and full do
# the same work; nothing is fitted.
load_decision_modules <- function(root, envir = parent.frame()) {
  source(file.path(root, "R/bayesian_pipeline.R"), local = envir)
  load_bayesian_modules(root, envir = envir)
  for (f in c("11_decision_theory.R", "decision_views.R", "decision_reporting.R")) {
    sys.source(file.path(root, "R", f), envir = envir)
  }
}

# Stop unless a saved artifact still has the hash recorded when its phase was closed.
decision_verified <- function(root, path, manifest) {
  z <- utils::read.csv(file.path(root, manifest), stringsAsFactors = FALSE)
  name <- if (path %in% z$path) path else basename(path)
  if (!name %in% z$path ||
      !identical(unname(tools::md5sum(file.path(root, path))), z$md5[match(name, z$path)])) {
    stop("Saved artifact differs from its manifest: ", path, call. = FALSE)
  }
  file.path(root, path)
}

decision_load_data <- function(root) {
  p <- readRDS(
    decision_verified(
      root, "outputs/bayesian/predictions.rds", "outputs/bayesian/artifact_manifest.csv"
    )
  )
  p <- p[p$predictors == "full_36", ]
  pick <- function(model, evaluation) {
    z <- p[
      p$model == model & p$evaluation == evaluation,
      c("student_id", "actual", "probability", "low", "high")
    ]
    rownames(z) <- NULL
    z
  }
  records <- bayes_load_data(root, bayes_config(root))
  classifier <- readRDS(
    decision_verified(
      root, "outputs/models/logistic_model.rds", "outputs/models/artifact_manifest.csv"
    )
  )
  v <- records$validation
  list(
    bayes = list(
      validation = pick("bayes_weak", "validation"),
      evaluation = pick("bayes_weak", "unused_training")
    ),
    classical = list(
      validation = pick("glm_matched", "validation"),
      evaluation = pick("glm_matched", "unused_training")
    ),
    phase4 = list(
      validation = data.frame(
        student_id = v$student_id,
        actual = p4_event(v$pass_status),
        probability = predict_failure_probability(
          classifier,
          v[, classifier$recipe$predictors, drop = FALSE]
        )
      )
    ),
    unused = records$unused_training
  )
}

run_phase9 <- function(root, mode = "smoke") {
  started <- Sys.time()
  load_decision_modules(root, envir = environment(run_phase9))
  for (p in c("ggplot2", "testthat")) require_project_package(p)
  out <- file.path(root, "outputs/decision")
  tests <- file.path(out, "tests")
  dir.create(tests, recursive = TRUE, showWarnings = FALSE)
  config <- decision_config(root)
  s <- config$settings
  invisible(verify_preservation(root))
  source(file.path(root, "tests/cases/decision_cases.R"), local = TRUE)
  test_file <- file.path(root, "tests/cases/run_cases.R")
  fixtures <- inf_run_cases(decision_fixture_cases(root, config), test_file, tests, "fixtures")
  if (any(fixtures$status != "PASS")) {
    stop("Cost-policy fixture tests failed; nothing was scored", call. = FALSE)
  }

  data <- decision_load_data(root)
  sources <- c("bayes", "classical", "phase4")
  cat("Phase 9: choosing cut-offs on validation, then locking them\n")
  selected <- lapply(data[sources], function(z) {
    decision_select(z$validation$actual, z$validation$probability, s)
  })
  policies <- do.call(rbind, lapply(sources, function(k) {
    decision_policies(selected[[k]]$chosen, k, s)
  }))
  lock <- decision_lock(policies, out)
  stability <- do.call(rbind, lapply(sources, function(k) {
    data.frame(
      source = k,
      decision_stability(data[[k]]$validation$actual, data[[k]]$validation$probability, s)
    )
  }))

  cat("Phase 9: scoring the locked policies\n")
  primary <- decision_evaluate(
    list(bayes = data$bayes$evaluation, classical = data$classical$evaluation),
    policies,
    s
  )
  b <- data$bayes$evaluation
  repeated <- decision_once(out, lock$md5, function() {
    t <- utils::read.csv(
      decision_verified(
        root, "outputs/models/test_predictions.csv", "outputs/models/artifact_manifest.csv"
      ),
      stringsAsFactors = FALSE
    )
    decision_evaluate(
      list(
        phase4 = data.frame(
          student_id = t$student_id,
          actual = p4_event(t$pass_status),
          probability = t$failure_probability
        )
      ),
      policies,
      s
    )$policies
  })
  different <- sum(primary$alert[, "bayes analytic"] != primary$alert[, "classical analytic"])
  result <- list(
    primary = primary,
    repeated = repeated,
    selected = selected,
    stability = stability,
    curve = decision_select(b$actual, b$probability, s)$grid,
    bands = decision_bands(b$actual, b$probability, s),
    checks = data.frame(decision_checks(b, s), different_alerts_bayes_classical = different),
    sensitivity = decision_sensitivity(b$actual, b$probability, s),
    scores = b[c("actual", "probability")],
    validation_n = nrow(data$bayes$validation)
  )
  result$views <- decision_views(data, primary$policies, repeated, s)
  export <- function(z, name) {
    z$synthetic <- TRUE
    z$simulated_costs <- TRUE
    write_table(z, file.path(out, paste0(name, ".csv")))
  }
  export(primary$policies, "primary_policies")
  export(primary$comparisons, "comparisons")
  export(stability, "cutoff_stability")
  export(result$curve, "cost_curve_primary")
  export(selected$bayes$grid, "cost_curve_validation")
  export(result$bands, "risk_bands")
  export(result$checks, "checks")
  export(result$sensitivity, "sensitivity")
  export(result$views$sweep, "every_limit_validation")
  export(result$views$matrices, "confusion_matrices")
  export(result$views$support, "support_costs")
  decision_write_figures(result, s, out)
  decision_write_views(result$views, s, out)
  decision_write_report(result, config, root)

  checks <- inf_run_cases(
    decision_result_cases(root, result, data, config),
    test_file,
    tests,
    "results"
  )
  all_tests <- rbind(
    data.frame(suite = "decision_fixtures", fixtures),
    data.frame(suite = "decision_results", checks)
  )
  write_table(all_tests, file.path(out, "all_tests.csv"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
  count <- function(x) sum(all_tests$status == x)
  write_table(
    data.frame(
      phase = 9,
      mode = mode,
      validation = nrow(data$bayes$validation),
      primary = nrow(b),
      reused_test = repeated$students[1],
      models_fitted = 0,
      tests = nrow(all_tests),
      passed = count("PASS"),
      failed = count("FAIL"),
      skipped = count("SKIP"),
      elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
      finished_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
      synthetic = TRUE
    ),
    file.path(out, "run_manifest.csv")
  )
  if (any(all_tests$status != "PASS")) {
    stop("Phase 9 incomplete; see outputs/decision/all_tests.csv", call. = FALSE)
  }
  cat(
    sprintf(
      "Phase 9 %s complete: %d cost-policy tests passed, 0 failed, 0 skipped. No model was fitted.\n",
      mode,
      nrow(all_tests)
    )
  )
  invisible(result)
}
