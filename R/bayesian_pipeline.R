# Phase 8 orchestration. --mode=full runs MCMC and saves the fits; --mode=smoke checks and reuses
# saved fits.
load_bayesian_modules <- function(root, envir = parent.frame()) {
  source(file.path(root, "R/predictive_pipeline.R"), local = envir)
  load_predictive_modules(root, envir = envir)
  for (f in c(
    "09_pca.R", "pca_reporting.R", "10_bayesian.R", "bayesian_posterior.R", "bayesian_reporting.R"
  )) {
    sys.source(file.path(root, "R", f), envir = envir)
  }
}

# Worker processes with the project library and modules loaded. Few workers: each R process with
# Stan needs about 0.4 GB.
bayes_cluster <- function(root, workers) {
  cl <- parallel::makePSOCKcluster(workers)
  parallel::clusterCall(
    cl,
    eval,
    bquote({
      source(file.path(.(root), "R/00_config.R"), local = globalenv())
      use_project_library(.(root))
      load_phase1_modules(.(root), envir = globalenv())
      source(file.path(.(root), "R/bayesian_pipeline.R"), local = globalenv())
      load_bayesian_modules(.(root), envir = globalenv())
      NULL
    }),
    envir = globalenv()
  )
  cl
}

bayes_load_data <- function(root, config) {
  cohort <- filter_undergraduates(
    load_dataset(data_file(root), expected_rows = 100000L),
    expected_n = 40248L
  )
  split <- utils::read.csv(
    file.path(root, "outputs/models/split_manifest.csv"),
    stringsAsFactors = FALSE
  )
  d <- pca_development_data(cohort, split) # Test rows are dropped here, before any Phase 8 fit.
  rows <- bayes_sample_rows(
    d$training$pass_status, config$settings$sample_n, config$settings$sample_seed
  )
  list(
    training = d$training,
    validation = d$validation,
    sample = d$training[rows, ],
    unused_training = d$training[-rows, ]
  )
}

bayes_designs <- function(data, config) {
  lapply(config$predictors, function(v) {
    recipe <- bayes_recipe(data$sample, v)
    list(
      recipe = recipe,
      X = bayes_matrix(recipe, data$sample),
      y = p4_event(data$sample$pass_status)
    )
  })
}

# Fit (full) or verify and load (smoke) the six main models and the small-sample study.
bayes_fit_stage <- function(root, data, designs, config, mode) {
  s <- config$settings
  dir <- file.path(root, "outputs/bayesian/fits")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  jobs <- unlist(
    lapply(names(designs), function(set) {
      lapply(BAYES_PRIORS, function(prior) {
        scale <- s[[paste0("prior_scale_", prior)]]
        z <- designs[[set]]
        list(
          label = paste(set, prior),
          file = file.path(dir, paste0(set, "_", prior, ".rds")),
          X = z$X,
          y = z$y,
          scale = scale,
          fingerprint = bayes_fingerprint(z$X, z$y, scale, config$frozen)
        )
      })
    }),
    recursive = FALSE
  )
  small_file <- file.path(dir, "small_sample.rds")
  small_print <- bayes_fingerprint(
    data$training$student_id, data$validation$student_id, config$frozen
  )
  repeat_file <- file.path(dir, "small_repeat.rds")
  repeat_print <- bayes_fingerprint(
    data$training$student_id, data$validation$student_id, config$frozen, BAYES_REPEAT
  )
  if (mode == "full") {
    run <- function(workers, x, f, ...) {
      cl <- bayes_cluster(root, workers)
      on.exit(parallel::stopCluster(cl))
      parallel::clusterApplyLB(cl, x, f, ...)
    }
    cat("Phase 8: fitting six Bayesian models (4 chains each, two models at a time)\n")
    # Larger models first, so the two workers finish at about the same time.
    done <- run(
      2L,
      rev(jobs),
      function(job, s) {
        fit <- bayes_fit_checked(
          function(iterations) {
            bayes_fit_stan(job$X, job$y, job$scale, s, cores = s$chains, iterations = iterations)
          },
          s$iterations
        )
        fit$fingerprint <- job$fingerprint
        saveRDS(fit, job$file)
        sprintf(
          "  %s: %s after %d attempt(s), %.0f s",
          job$label,
          if (fit$gate$passed) "converged" else "NOT CONVERGED",
          fit$attempts,
          fit$seconds
        )
      },
      s = s
    )
    cat(rev(unlist(done)), sep = "\n")
    cat(
      sprintf(
        "Phase 8: small-sample study (60 planned samples, then %d repeat samples)\n",
        length(BAYES_REPEAT$replicates)
      )
    )
    grid <- rbind(
      expand.grid(replicate = seq_len(s$small_replicates), n = rev(s$small_sizes)),
      expand.grid(replicate = BAYES_REPEAT$replicates, n = BAYES_REPEAT$n)
    )
    keep <- unique(c("student_id", "pass_status", config$predictors$core_4))
    small <- run(
      8L,
      lapply(seq_len(nrow(grid)), function(i) grid[i, ]),
      function(g, training, validation, predictors, s) {
        bayes_small_replicate(g$n, g$replicate, training, validation, predictors, s)
      },
      training = data$training[keep],
      validation = data$validation[keep],
      predictors = config$predictors$core_4,
      s = s
    )
    small <- do.call(rbind, small)
    small <- small[order(small$n, small$replicate), ]
    rownames(small) <- NULL
    again <- small$replicate %in% BAYES_REPEAT$replicates
    saveRDS(list(table = small[!again, ], fingerprint = small_print), small_file)
    saveRDS(list(table = small[again, ], fingerprint = repeat_print), repeat_file)
  }
  if (!all(file.exists(c(vapply(jobs, `[[`, "", "file"), small_file, repeat_file)))) return(NULL)
  fits <- lapply(jobs, function(job) {
    bayes_check_saved(readRDS(job$file), job$fingerprint, job$label)
  })
  names(fits) <- vapply(jobs, `[[`, "", "label")
  list(
    fits = fits,
    small = bayes_check_saved(readRDS(small_file), small_print, "small-sample study")$table,
    small_repeat = bayes_check_saved(readRDS(repeat_file), repeat_print, "small-sample repeat")$table
  )
}

# All predictions, comparisons and checks from the fitted models.
bayes_analyse <- function(root, data, designs, stage, config) {
  s <- config$settings
  evaluation <- c("validation", "unused_training")
  glm <- list()
  rows <- list()
  jobs <- list()
  identify <- function(set, model, e) {
    data.frame(
      predictors = set,
      model = model,
      evaluation = e,
      student_id = data[[e]]$student_id,
      actual = p4_event(data[[e]]$pass_status)
    )
  }
  for (set in names(designs)) {
    z <- designs[[set]]
    matched <- bayes_fit_glm(z$X, z$y, s$separation_limit)
    glm[[paste(set, "glm_matched")]] <- matched
    for (e in evaluation) {
      V <- bayes_matrix(z$recipe, data[[e]])
      rows[[length(rows) + 1L]] <- data.frame(
        identify(set, "glm_matched", e),
        probability = bayes_glm_predict(matched, V),
        low = NA_real_,
        high = NA_real_
      )
      for (prior in BAYES_PRIORS) {
        jobs[[length(jobs) + 1L]] <- list(
          set = set,
          model = paste0("bayes_", prior),
          evaluation = e,
          draws = stage$fits[[paste(set, prior)]]$draws,
          X = V
        )
      }
    }
    # Context only: same predictors, all training records, so preprocessing is learned from all of
    # them too.
    recipe <- bayes_recipe(data$training, config$predictors[[set]])
    full <- bayes_fit_glm(
      bayes_matrix(recipe, data$training), p4_event(data$training$pass_status), s$separation_limit
    )
    glm[[paste(set, "glm_full")]] <- full
    rows[[length(rows) + 1L]] <- data.frame(
      identify(set, "glm_full", "validation"),
      probability = bayes_glm_predict(full, bayes_matrix(recipe, data$validation)),
      low = NA_real_,
      high = NA_real_
    )
  }
  cl <- bayes_cluster(root, 6L)
  on.exit(parallel::stopCluster(cl))
  predicted <- parallel::clusterApplyLB(
    cl,
    jobs,
    function(j, level) bayes_predict(j$draws, j$X, level),
    level = s$credible_level
  )
  for (i in seq_along(jobs)) {
    rows[[length(rows) + 1L]] <- data.frame(
      identify(jobs[[i]]$set, jobs[[i]]$model, jobs[[i]]$evaluation),
      probability = predicted[[i]]$mean,
      low = predicted[[i]]$low,
      high = predicted[[i]]$high
    )
  }
  predictions <- do.call(rbind, rows)
  metrics <- bayes_metric_table(predictions)

  score <- data$sample$previous_exam_score
  edges <- unique(stats::quantile(score, seq(0, 1, .1)))
  groups <- list(
    previous_exam_score_tenth = as.integer(cut(score, edges, include.lowest = TRUE)),
    exam_difficulty = ifelse(
      is.na(data$sample$exam_difficulty),
      "Missing",
      as.character(data$sample$exam_difficulty)
    )
  )
  samples <- unique(stage$small[c("n", "replicate")])
  samples <- bayes_small_extremes(
    samples, data$training, data$validation, config$predictors$core_4, s
  )
  small_summary <- bayes_small_summary(stage$small, s)
  small_summary$near_zero_risk <- tapply(samples$near_zero_risk, samples$n, sum)[
    as.character(small_summary$n)
  ]
  again <- bayes_small_extremes(
    unique(stage$small_repeat[c("n", "replicate")]),
    data$training,
    data$validation,
    config$predictors$core_4,
    s
  )
  each <- function(f) {
    do.call(rbind, lapply(names(stage$fits), function(label) {
      k <- strsplit(label, " ", fixed = TRUE)[[1]]
      data.frame(
        predictors = k[1],
        prior = k[2],
        f(stage$fits[[label]], designs[[k[1]]]),
        row.names = NULL
      )
    }))
  }
  list(
    fits = stage$fits,
    glm = glm,
    recipes = lapply(designs, `[[`, "recipe"),
    X = lapply(designs, `[[`, "X"),
    sample_fail = p4_event(data$sample$pass_status),
    predictions = predictions,
    metrics = metrics,
    comparison = bayes_comparison_table(predictions, metrics, s),
    coefficients = bayes_coefficient_table(
      stage$fits[["core_4 weak"]], glm[["core_4 glm_matched"]], s$credible_level
    ),
    convergence = each(function(f, z) {
      data.frame(
        max_rhat = max(f$parameters$rhat),
        min_ess_bulk = min(f$parameters$ess_bulk),
        min_ess_tail = min(f$parameters$ess_tail),
        divergent = sum(f$chains$divergent),
        treedepth_hits = sum(f$chains$treedepth_hits),
        min_ebfmi = min(f$chains$ebfmi),
        iterations = f$iterations,
        attempts = f$attempts,
        passed = f$gate$passed,
        seconds = f$seconds
      )
    }),
    parameters = each(function(f, z) f$parameters),
    prior_scales = each(function(f, z) {
      data.frame(
        term = c("(Intercept, centred predictors)", names(f$prior$coefficient_scale)),
        distribution = "normal",
        location = 0,
        scale = c(f$prior$intercept_scale, f$prior$coefficient_scale)
      )
    }),
    prior_predictive = each(function(f, z) {
      bayes_prior_predictive(
        z$X, f$prior$coefficient_scale, f$prior$intercept_scale, s$predictive_draws,
        s$predictive_seed
      )
    }),
    posterior_predictive = do.call(rbind, lapply(names(designs), function(set) {
      data.frame(
        predictors = set,
        bayes_posterior_predictive(
          stage$fits[[paste(set, "weak")]]$draws, designs[[set]]$X, designs[[set]]$y, groups,
          s$predictive_draws, s$predictive_seed, s$credible_level
        )
      )
    })),
    small = stage$small,
    small_summary = small_summary,
    small_repeat = stage$small_repeat,
    repeat_summary = bayes_repeat_summary(stage$small_repeat, again, s),
    timing = do.call(rbind, lapply(names(designs), function(set) {
      data.frame(
        predictors = set,
        bayes_seconds = stage$fits[[paste(set, "weak")]]$seconds,
        bayes_longest_chain_seconds = stage$fits[[paste(set, "weak")]]$longest_chain_seconds,
        glm_seconds = glm[[paste(set, "glm_matched")]]$seconds
      )
    }))
  )
}

run_phase8 <- function(root, mode = "smoke") {
  started <- Sys.time()
  load_bayesian_modules(root, envir = environment(run_phase8))
  for (p in c("ggplot2", "testthat")) require_project_package(p)
  out <- file.path(root, "outputs/bayesian")
  tests <- file.path(out, "tests")
  dir.create(tests, recursive = TRUE, showWarnings = FALSE)
  status <- function(state, reason) {
    write_table(
      data.frame(
        state = state,
        reason = reason,
        mode = mode,
        checked_utc = format(Sys.time(), tz = "UTC", usetz = TRUE)
      ),
      file.path(out, "status.csv")
    )
  }
  stan <- all(
    vapply(c("rstanarm", "rstan", "posterior"), requireNamespace, logical(1), quietly = TRUE)
  )
  if (!stan) {
    status(
      "not run",
      "rstanarm, rstan or posterior is not installed; run scripts/setup_environment.R"
    )
    cat(
      "Phase 8 NOT RUN: Stan packages are not installed. No Bayesian result is claimed. See scripts/setup_environment.R.\n"
    )
    return(invisible(NULL))
  }
  config <- bayes_config(root)
  invisible(verify_preservation(root))
  data <- bayes_load_data(root, config)
  designs <- bayes_designs(data, config)
  source(file.path(root, "tests/cases/bayesian_cases.R"), local = TRUE)
  test_file <- file.path(root, "tests/cases/run_cases.R")
  fixtures <- inf_run_cases(
    bayes_fixture_cases(root, data$training, config),
    test_file,
    tests,
    "fixtures"
  )
  if (any(fixtures$status != "PASS")) {
    stop("Bayesian fixture tests failed; models not run", call. = FALSE)
  }

  stage <- bayes_fit_stage(root, data, designs, config, mode)
  if (is.null(stage)) {
    status("not run", "no saved fits; run --mode=full")
    cat(
      "Phase 8 NOT RUN: no saved Bayesian fits. Fixture tests passed, but no result is claimed. Run --phase=8 --mode=full.\n"
    )
    return(invisible(NULL))
  }
  failed <- names(Filter(function(f) !f$gate$passed, stage$fits))
  if (length(failed)) {
    status("not converged", paste(failed, collapse = "; "))
    stop(
      "Convergence gate failed after the planned refit: ",
      paste(failed, collapse = "; "),
      ". No posterior result is reported.",
      call. = FALSE
    )
  }

  cat("Phase 8: comparing Bayesian and classical models (training sample and validation only)\n")
  result <- bayes_analyse(root, data, designs, stage, config)
  result$extra <- bayes_posterior_results(
    result, data$validation, config$settings$credible_level, bayes_alert_limit(root)
  )
  export <- function(name, z = result[[name]]) {
    z$synthetic <- TRUE
    write_table(z, file.path(out, paste0(name, ".csv")))
  }
  for (name in c(
      "metrics", "comparison", "coefficients", "convergence", "parameters", "prior_scales",
      "prior_predictive", "posterior_predictive", "small_summary", "small_repeat", "repeat_summary",
      "timing"
    )) {
    export(name)
  }
  export("small_sample", result$small)
  export("posterior_summary", result$extra$summary)
  export("example_risks", result$extra$examples)
  export("risk_spread", result$extra$spread)
  export("sample_ids", data.frame(student_id = data$sample$student_id))
  saveRDS(result$predictions, file.path(out, "predictions.rds"))
  saveRDS(
    list(recipes = result$recipes, glm = result$glm, event = "Fail", synthetic = TRUE),
    file.path(out, "models.rds")
  )
  bayes_write_figures(result, config$settings, out)
  bayes_write_report(result, config, root)

  checks <- inf_run_cases(
    bayes_result_cases(root, result, data, config),
    test_file,
    tests,
    "results"
  )
  all_tests <- rbind(
    data.frame(suite = "bayesian_fixtures", fixtures),
    data.frame(suite = "bayesian_results", checks)
  )
  write_table(all_tests, file.path(out, "all_tests.csv"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
  count <- function(x) sum(all_tests$status == x)
  write_table(
    data.frame(
      phase = 8,
      mode = mode,
      sample = nrow(data$sample),
      unused_training = nrow(data$unused_training),
      validation = nrow(data$validation),
      test_rows_used = 0,
      tests = nrow(all_tests),
      passed = count("PASS"),
      failed = count("FAIL"),
      skipped = count("SKIP"),
      rstanarm = as.character(utils::packageVersion("rstanarm")),
      stan = rstan::stan_version(),
      elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
      finished_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
      synthetic = TRUE
    ),
    file.path(out, "run_manifest.csv")
  )
  status("computed", "all fits passed the convergence gate")
  if (any(all_tests$status != "PASS")) {
    stop("Phase 8 incomplete; see outputs/bayesian/all_tests.csv", call. = FALSE)
  }
  cat(
    sprintf(
      "Phase 8 %s complete: %d Bayesian tests passed, 0 failed, 0 skipped. No test-partition record was used.\n",
      mode,
      nrow(all_tests)
    )
  )
  invisible(result)
}
