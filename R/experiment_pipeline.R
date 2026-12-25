# Phase 10 orchestration (experimental design): planning inputs, sample sizes, simulated checks,
# trial protocol. Smoke and full do the same work.
load_design_modules <- function(root, envir = parent.frame()) {
  source(file.path(root, "R/decision_pipeline.R"), local = envir)
  load_decision_modules(root, envir = envir)
  for (f in c("12_experimental_design.R", "experiment_reporting.R")) {
    sys.source(file.path(root, "R", f), envir = envir)
  }
}

# Training records for planning, and the Phase 9 scoring records with their saved Bayesian
# probabilities for the alert-policy link.
design_load_data <- function(root) {
  records <- bayes_load_data(root, bayes_config(root))
  p <- readRDS(
    decision_verified(
      root, "outputs/bayesian/predictions.rds", "outputs/bayesian/artifact_manifest.csv"
    )
  )
  p <- p[p$predictors == "full_36" & p$model == "bayes_weak" & p$evaluation == "unused_training", ]
  comparisons <- utils::read.csv(
    decision_verified(
      root, "outputs/decision/comparisons.csv", "outputs/decision/artifact_manifest.csv"
    ),
    stringsAsFactors = FALSE
  )
  u <- records$unused_training
  stopifnot(identical(as.character(p$student_id), as.character(u$student_id)))
  list(
    training = records$training[
      c("student_id", "exam_score", "previous_exam_score", "exam_difficulty")
    ],
    link = data.frame(exam_score = u$exam_score, probability = p$probability),
    phase9_saving = -comparisons$relative[
      comparisons$policy == "bayes analytic" & comparisons$reference == "bayes default_050"
    ]
  )
}

design_compute <- function(data, s) {
  planning <- design_planning(data$training, s)
  sizes <- design_sizes(planning, s)
  main <- sizes[sizes$effect == s$planning_effect_marks & sizes$power == s$power_main, ]
  three <- main[match(c("crd", "rcbd", "ancova"), main$design), ]
  chosen <- as.list(
    three[three$design == design_choose(three$design, three$analysed, s$simplicity_margin), ]
  )
  cutoffs <- c(formula = decision_cutoff(100, 15), usual = .5)
  link <- function(effects) {
    design_link(
      data$link$exam_score, data$link$probability, cutoffs, effects, 100, 15, s$pass_mark,
      s$maximum_mark
    )
  }
  grid <- link(seq(min(s$link_effects_marks), max(s$link_effects_marks), by = s$link_grid_step))
  cost <- function(k) grid$cost_per_1000[grid$policy == k]
  at <- unique(grid$effect)
  even <- data.frame(
    compared_with = c("usual", "none"),
    gain_needed = c(
      design_break_even(at, cost("formula"), cost("usual")),
      design_break_even(at, cost("formula"), cost("none"))
    )
  )
  even$share_now_passing <- vapply(
    even$gain_needed,
    function(e) {
      z <- grid[grid$policy == "formula" & abs(grid$effect - e) < 1e-9, ]
      if (is.na(e) || !nrow(z)) NA_real_ else z$now_pass / z$alerted_failing
    },
    0
  )
  list(
    planning = planning,
    sizes = sizes,
    main = main,
    chosen = chosen,
    adjustments = design_adjustments(chosen, s),
    failures = design_failures(planning, chosen, s),
    link = link(s$link_effects_marks),
    grid = grid,
    break_even = even,
    phase9_saving = data$phase9_saving
  )
}

# One simulated trial, analysed exactly as the trial protocol says. Student numbers are made up.
design_example <- function(result, s) {
  k <- result$chosen
  n <- k$randomised
  x <- inf_seed(s$demo_seed, function() {
    r <- result$planning$records
    x <- r[sample.int(nrow(r), n, replace = TRUE), c("score", "previous", "block")]
    x$stays <- stats::runif(n) >= s$dropout_share
    x
  })
  a <- design_randomise(
    sprintf("DEMO_%04d", seq_len(n)), as.character(x$block), s$demo_seed, s$block_sizes
  )
  x$support <- as.integer(a$group == "Support first")
  x$score <- pmin(s$maximum_mark, x$score + k$effect * x$support)
  done <- x[x$stays, ]
  main <- design_analyse(done, s$alpha)
  fit <- stats::lm(score ~ support + block + previous, done)
  robust <- sqrt(inf_hc3(fit, 2)$vcov[2, 2])
  q <- stats::qt(1 - s$alpha / 2, fit$df.residual)
  b <- stats::coef(fit)[["support"]]
  whole <- stats::lm(score ~ support * block + previous, done)
  fails <- table(done$support, done$score < s$pass_mark, done$block)
  risk <- inf_risk_difference(
    c(sum(fails["1", "TRUE", ]), sum(fails["0", "TRUE", ])),
    as.numeric(table(done$support)[c("1", "0")])
  )
  list(
    allocation = a,
    analysed = nrow(done),
    main = main,
    chosen = main[main$design == k$design, ],
    robust = c(low = b - q * robust, high = b + q * robust),
    interaction_p = stats::anova(fit, whole)[2, "Pr(>F)"],
    failing = risk,
    failing_p = stats::mantelhaen.test(fails, correct = FALSE)$p.value
  )
}

run_phase10 <- function(root, mode = "smoke") {
  started <- Sys.time()
  load_design_modules(root, envir = environment(run_phase10))
  for (p in c("ggplot2", "testthat")) require_project_package(p)
  out <- file.path(root, "outputs/experiment")
  tests <- file.path(out, "tests")
  dir.create(tests, recursive = TRUE, showWarnings = FALSE)
  config <- design_config(root)
  s <- config$settings
  invisible(verify_preservation(root))
  source(file.path(root, "tests/cases/experiment_cases.R"), local = TRUE)
  test_file <- file.path(root, "tests/cases/run_cases.R")
  fixtures <- inf_run_cases(design_fixture_cases(root, config), test_file, tests, "fixtures")
  if (any(fixtures$status != "PASS")) {
    stop("Experiment-design fixture tests failed; nothing was computed", call. = FALSE)
  }

  cat("Phase 10: sample sizes from the training records\n")
  data <- design_load_data(root)
  result <- design_compute(data, s)
  result$example <- design_example(result, s)
  cat("Phase 10: checking the formulas with simulated trials\n")
  workers <- parallel::makePSOCKcluster(max(1L, min(4L, parallel::detectCores() - 1L)))
  on.exit(parallel::stopCluster(workers), add = TRUE)
  parallel::clusterCall(
    workers,
    function(root) {
      for (f in c("04_statistical_inference.R", "12_experimental_design.R")) {
        sys.source(file.path(root, "R", f), envir = globalenv())
      }
    },
    root
  )
  result$simulation <- design_scenarios(result$planning, result$chosen, s, function(x, f) {
    environment(f) <- list2env(as.list(environment(f)), parent = globalenv())
    parallel::parLapply(workers, x, f)
  })
  export <- function(z, name) {
    z$planning_only <- TRUE
    z$synthetic <- TRUE
    write_table(z, file.path(out, paste0(name, ".csv")))
  }
  p <- result$planning
  export(
    data.frame(
      records = p$n,
      mean = p$mean,
      sd = p$sd,
      correlation = p$correlation,
      failing = p$failing,
      low_cut = p$cuts[1],
      high_cut = p$cuts[2]
    ),
    "planning_inputs"
  )
  export(p$blocks, "planning_blocks")
  export(p$designs, "planning_designs")
  export(result$sizes, "sample_sizes")
  export(as.data.frame(result$chosen), "recommended_design")
  export(result$adjustments, "sharing_and_groups")
  export(result$failures, "failure_outcome")
  export(result$link, "alert_policy_link")
  export(result$break_even, "gain_needed")
  z <- result$simulation
  z$simulated <- TRUE
  export(z, "simulation")
  z <- result$example$allocation
  z$simulated <- TRUE
  export(z, "example_allocation_SIMULATED")
  z <- result$example$main
  z$simulated <- TRUE
  export(z, "example_analysis_SIMULATED")
  design_write_figures(result, s, out)
  design_write_report(result, config, root)
  design_write_trial(result, config, root)

  checks <- inf_run_cases(
    design_result_cases(root, result, data, config),
    test_file,
    tests,
    "results"
  )
  all_tests <- rbind(
    data.frame(suite = "design_fixtures", fixtures),
    data.frame(suite = "design_results", checks)
  )
  write_table(all_tests, file.path(out, "all_tests.csv"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
  count <- function(x) sum(all_tests$status == x)
  write_table(
    data.frame(
      phase = 10,
      part = "experimental design",
      mode = mode,
      planning_records = p$n,
      real_trials_run = 0,
      simulated_trials = sum(result$simulation$trials[result$simulation$design == "ancova"]),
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
    stop("Phase 10 incomplete; see outputs/experiment/all_tests.csv", call. = FALSE)
  }
  cat(
    sprintf(
      "Phase 10 %s complete (experimental design): %d design tests passed, 0 failed, 0 skipped. No trial has been run.\n",
      mode,
      nrow(all_tests)
    )
  )
  invisible(result)
}
