# Phase 8 (Bayesian) cases. Fixtures use training-partition rows or simulated data; no
# test-partition record is read.
bayes_close <- function(x, y, tol = 1e-8) {
  stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = tol)))
}

bayes_fails <- function(expr, pattern) {
  e <- tryCatch({
    force(expr)
    NULL
  }, error = identity)
  # The expected message is required, so a missing function can never count as a pass.
  stopifnot(inherits(e, "error"), grepl(pattern, conditionMessage(e)))
}

bayes_fixture_cases <- function(root, training, config) {
  s <- config$settings
  d <- training[seq_len(600), ]
  quick <- utils::modifyList(s, list(chains = 2, iterations = 600))
  simulated <- function(n, slope) {
    p4_seed(77L, function() {
      x <- stats::rnorm(n)
      list(X = cbind(x = x), y = stats::rbinom(n, 1, stats::plogis(-.5 + slope * x)))
    })
  }
  # Draw array with the layout of a Stan fit: iterations x chains x parameters.
  chains <- function(shift = 0, rho = 0) {
    p4_seed(5L, function() {
      one <- function(k) {
        e <- stats::rnorm(1000)
        if (rho > 0) e <- as.numeric(stats::filter(e, rho, "recursive"))
        e + if (k == 4) shift else 0
      }
      array(vapply(1:4, one, numeric(1000)), c(1000, 4, 1), list(NULL, NULL, "b"))
    })
  }
  sampler <- function(divergent = 0, depth = 0, ebfmi = 1) {
    data.frame(
      chain = 1:4,
      divergent = c(divergent, 0, 0, 0),
      treedepth_hits = c(depth, 0, 0, 0),
      ebfmi = c(ebfmi, 1, 1, 1)
    )
  }
  gate <- function(...) bayes_gate(bayes_parameter_diagnostics(chains(...)), sampler(), s)$passed

  list(
    "Frozen settings use the four original predictors and all 36 eligible predictors" = function() {
      stopifnot(
        identical(
          config$predictors$core_4,
          c(
            "previous_exam_score", "attendance_percentage", "study_hours_per_day",
            "practice_tests_completed"
          )
        )
      )
      eligible <- predictive_contract()
      stopifnot(
        length(config$predictors$full_36) == 36L,
        setequal(config$predictors$full_36, eligible$variable[eligible$retrospective_eligible])
      )
      stopifnot(s$sample_n == 10000, s$chains == 4, s$iterations == 2000, s$prior_scale_weak == 2.5)
    },
    "A changed protocol or settings file stops the run" = function() {
      copy <- file.path(tempdir(), "bayes_freeze")
      on.exit(unlink(copy, recursive = TRUE))
      for (p in c(
          "outputs/bayesian/protocol_freeze.csv", "config/phase8_bayesian_settings.csv",
          "docs/PHASE8_ANALYSIS_PROTOCOL.md"
        )) {
        dir.create(dirname(file.path(copy, p)), recursive = TRUE, showWarnings = FALSE)
        file.copy(file.path(root, p), file.path(copy, p), overwrite = TRUE)
      }
      stopifnot(identical(bayes_config(copy)$settings, s))
      cat("\n", file = file.path(copy, "docs/PHASE8_ANALYSIS_PROTOCOL.md"), append = TRUE)
      bayes_fails(bayes_config(copy), "changed after it was frozen")
    },
    "Stratified sample keeps the training Fail share, repeats exactly and restores the RNG" = function() {
      set.seed(3)
      before <- get(".Random.seed", .GlobalEnv)
      a <- bayes_sample_rows(training$pass_status, 10000, 8101)
      b <- bayes_sample_rows(training$pass_status, 10000, 8101)
      stopifnot(
        identical(a, b),
        identical(before, get(".Random.seed", .GlobalEnv)),
        length(a) == 10000L,
        !anyDuplicated(a),
        all(a %in% seq_len(nrow(training)))
      )
      stopifnot(
        sum(training$pass_status[a] == "Fail") ==
          round(10000 * mean(training$pass_status == "Fail"))
      )
      stopifnot(!identical(a, bayes_sample_rows(training$pass_status, 10000, 1)))
    },
    "Preprocessing learns medians from the sampled rows only" = function() {
      recipe <- bayes_recipe(d, config$predictors$core_4)
      holes <- d
      holes$attendance_percentage <- NA_real_
      X <- bayes_matrix(recipe, holes)
      bayes_close(
        unique(X[, "attendance_percentage"]),
        stats::median(d$attendance_percentage, na.rm = TRUE)
      )
      stopifnot(identical(recipe$training_ids, d$student_id), is.null(rownames(X)))
    },
    "Classical fit equals stats::glm and models Fail as the event" = function() {
      X <- bayes_matrix(bayes_recipe(d, config$predictors$core_4), d)
      y <- p4_event(d$pass_status)
      a <- bayes_fit_glm(X, y)
      b <- stats::glm(y ~ X, family = stats::binomial())
      bayes_close(a$coefficients, stats::coef(b))
      bayes_close(a$se, sqrt(diag(stats::vcov(b))), 1e-6)
      stopifnot(a$coefficients["previous_exam_score"] < 0, !a$separated)
    },
    "Complete separation is flagged and still returns probabilities" = function() {
      X <- cbind(x = c(-3:-1, 1:3))
      a <- bayes_fit_glm(X, c(0, 0, 0, 1, 1, 1))
      p <- bayes_glm_predict(a, X)
      stopifnot(a$separated, all(is.finite(p) & p >= 0 & p <= 1))
    },
    "Failure probability is the posterior mean, not the mean coefficient plugged in" = function() {
      draws <- array(c(0, 2, 0, 2, 1, 3, 1, 3), c(2, 2, 2), list(NULL, NULL, c("(Intercept)", "x")))
      X <- cbind(x = c(-1, 0, 2))
      p <- bayes_predict(draws, X, .95)
      eta <- rbind(0 + 1 * X[, 1], 2 + 3 * X[, 1])
      bayes_close(p$mean, colMeans(stats::plogis(eta)))
      stopifnot(abs(p$mean[2] - stats::plogis(1)) > .01, all(p$low <= p$mean & p$mean <= p$high))
      bayes_close(bayes_predict(draws, X, .95, chunk = 1L)$mean, p$mean)
    },
    "Columns must match the fitted coefficients in name and order" = function() {
      draws <- array(0, c(2, 2, 3), list(NULL, NULL, c("(Intercept)", "a", "b")))
      bayes_fails(bayes_predict(draws, cbind(b = 1, a = 1), .95), "columns do not match")
    },
    "Convergence gate passes good chains and rejects shifted or sticky ones" = function() {
      stopifnot(gate(), !gate(shift = 1), !gate(rho = .98))
    },
    "Convergence gate rejects divergences, treedepth hits and low E-BFMI" = function() {
      p <- bayes_parameter_diagnostics(chains())
      stopifnot(
        !bayes_gate(p, sampler(divergent = 1), s)$passed,
        !bayes_gate(p, sampler(depth = 1), s)$passed,
        !bayes_gate(p, sampler(ebfmi = .1), s)$passed
      )
    },
    "A failed gate triggers exactly one refit with twice the iterations" = function() {
      used <- numeric()
      attempt <- function(good_after) {
        used <<- numeric()
        bayes_fit_checked(
          function(iterations) {
            used <<- c(used, iterations)
            list(gate = list(passed = length(used) > good_after))
          },
          2000
        )
      }
      stopifnot(attempt(0)$attempts == 1, identical(used, 2000))
      stopifnot(attempt(1)$gate$passed, identical(used, c(2000, 4000)))
      z <- attempt(9)
      stopifnot(!z$gate$passed, z$attempts == 2, identical(used, c(2000, 4000)))
    },
    "Prior predictive spread grows with the prior scale" = function() {
      X <- cbind(x = seq(-2, 2, length.out = 50))
      run <- function(b, a) bayes_prior_predictive(X, c(x = b), a, 400, 1L)
      zero <- run(1e-9, 1e-9)
      bayes_close(c(zero$fail_share_low, zero$fail_share_high), c(.5, .5), 1e-6)
      stopifnot(run(10, 10)$extreme_share > run(.5, .5)$extreme_share)
    },
    "Posterior predictive check accepts matching data and flags a wrong group" = function() {
      n <- 4000
      draws <- array(stats::qlogis(.3), c(50, 2, 1), list(NULL, NULL, "(Intercept)"))
      X <- matrix(numeric(), n, 0)
      y <- rep(c(rep(1, 3), rep(0, 7)), n / 10)
      g <- rep(c("a", "b"), each = n / 2)
      good <- bayes_posterior_predictive(draws, X, y, list(group = g), 100, 2L, .95)
      stopifnot(all(good$inside), sum(good$n[good$variable == "group"]) == n)
      wrong <- y
      wrong[g == "a"] <- rep(c(1, 0), n / 4)
      z <- bayes_posterior_predictive(draws, X, wrong, list(group = g), 100, 2L, .95)
      stopifnot(!z$inside[z$level == "a"], z$inside[z$level == "b"])
    },
    "Small-sample rule needs both a 1% median gain and 15 wins of 20" = function() {
      table <- function(change) {
        data.frame(
          n = 100,
          replicate = 1:20,
          model = "bayes_weak",
          log_loss = 1 + change,
          glm_log_loss = 1,
          separated = FALSE,
          sampler_warning = FALSE
        )
      }
      verdict <- function(change) bayes_small_summary(table(change), s)$helps
      stopifnot(
        verdict(rep(-.02, 20)), !verdict(rep(-.005, 20)), !verdict(c(rep(-.02, 14), rep(.02, 6))),
        verdict(c(rep(-.02, 15), rep(.02, 5)))
      )
    },
    "Repeat study keeps the 75% win rule and reports near-zero cases separately" = function() {
      table <- function(change) {
        data.frame(
          n = 100,
          replicate = 101:300,
          model = "bayes_weak",
          log_loss = 1 + change,
          glm_log_loss = 1,
          separated = FALSE,
          sampler_warning = FALSE
        )
      }
      near <- data.frame(
        n = 100,
        replicate = 101:300,
        near_zero_risk = rep(c(TRUE, FALSE), c(10, 190))
      )
      run <- function(wins) {
        bayes_repeat_summary(
          table(c(rep(-.3, 10), rep(-.02, wins - 10), rep(.02, 200 - wins))),
          near,
          s
        )
      }
      stopifnot(
        run(150)$helps, !run(149)$helps, run(150)$samples == 200, run(150)$near_zero_risk == 10
      )
      bayes_close(run(150)$near_zero_change, -.3)
      stopifnot(
        !any(BAYES_REPEAT$replicates %in% seq_len(s$small_replicates)),
        length(BAYES_REPEAT$replicates) == 200L
      )
    },
    "Repeat wording follows the computed verdict" = function() {
      z <- data.frame(
        n = 100,
        model = c("bayes_weak", "bayes_tight"),
        median_change = c(-.004, -.012),
        wins = c(180, 155),
        samples = 200,
        near_zero_risk = 20,
        near_zero_change = c(-.3, -.35),
        helps = c(FALSE, TRUE)
      )
      say <- function(h) {
        z$helps <- h
        bayes_repeat_sentence(z)
      }
      stopifnot(
        grepl("only the tight prior (0.5)", say(c(FALSE, TRUE)), fixed = TRUE),
        grepl("Neither prior meets", say(c(FALSE, FALSE))),
        grepl("Both priors meet", say(c(TRUE, TRUE)))
      )
      stopifnot(
        all(
          vapply(
            list(c(FALSE, FALSE), c(TRUE, TRUE)),
            function(h) grepl("180 of 200", say(h)) && grepl("after seeing the results", say(h)),
            logical(1)
          )
        )
      )
    },
    "Report wording handles tiny times, missing indicators and prior ranges" = function() {
      stopifnot(
        bayes_seconds(0) == "less than 0.1 seconds",
        bayes_seconds(.18) == "0.2 seconds",
        bayes_seconds(61.4) == "61 seconds"
      )
      stopifnot(
        bayes_words("attendance_percentage__missing") == "attendance percentage missing (yes/no)",
        bayes_words("study_hours_per_day") == "study hours per day"
      )
      z <- data.frame(extreme_share = c(.64, .95))
      stopifnot(
        grepl("64% to 95%", bayes_prior_sentence(z), fixed = TRUE),
        !grepl("Most students", bayes_prior_sentence(data.frame(extreme_share = c(.1, .95))))
      )
    },
    "Small samples where the classical model gives near-zero risks are counted" = function() {
      full <- training[!is.na(training$attendance_percentage), ][seq_len(3000), ]
      gap <- full
      gap$attendance_percentage[which(gap$pass_status == "Pass")[1:500]] <- NA # Missing only among passing students.
      grid <- data.frame(n = 100, replicate = 1:2)
      run <- function(d) bayes_small_extremes(grid, d, gap, config$predictors$core_4, s)
      stopifnot(all(run(gap)$near_zero_risk), !any(run(full)$near_zero_risk))
    },
    "Reversing the event flips the estimate and swaps the interval ends" = function() {
      stopifnot(identical(bayes_flip(c(-.48, -.52, -.44)), c(.48, .44, .52)))
    },
    "Phase 8 modules never set directories, install packages or open the test vault" = function() {
      text <- unlist(
        lapply(
          file.path(root, "R", c("10_bayesian.R", "bayesian_reporting.R", "bayesian_pipeline.R")),
          readLines
        )
      )
      stopifnot(!any(grepl("setwd\\(|install[.]packages\\(|test_vault|test_predictions", text)))
    },
    "Stan matches a posterior computed on a grid without Stan" = function() {
      z <- simulated(60, .8)
      fit <- bayes_fit_stan(z$X, z$y, 2.5, s, cores = 1)
      sx <- stats::sd(z$X[, 1])
      a <- seq(-3, 2, length.out = 301)
      b <- seq(-2, 4, length.out = 301)
      m <- mean(z$X[, 1])
      # The intercept prior applies to centred predictors, so the grid uses the centred intercept.
      logp <- outer(a, b, Vectorize(function(a, b) {
        e <- a + b * (z$X[, 1] - m)
        sum(z$y * e - log1p(exp(e))) + stats::dnorm(a, 0, 10, log = TRUE) +
          stats::dnorm(b, 0, 2.5 / sx, log = TRUE)
      }))
      w <- exp(logp - max(logp))
      w <- w / sum(w)
      mean_b <- sum(colSums(w) * b)
      sd_b <- sqrt(sum(colSums(w) * (b - mean_b)^2))
      draws <- as.vector(fit$draws[, , "x"])
      stopifnot(
        fit$gate$passed, abs(mean(draws) - mean_b) < .08 * sd_b,
        abs(stats::sd(draws) / sd_b - 1) < .08
      )
      bayes_close(fit$prior$coefficient_scale, 2.5 / sx, 1e-6)
    },
    "Stan repeats exactly with one seed and a tighter prior shrinks the slope" = function() {
      z <- simulated(40, 1.5)
      a <- bayes_fit_stan(z$X, z$y, 2.5, quick, cores = 1)
      b <- bayes_fit_stan(z$X, z$y, 2.5, quick, cores = 1)
      stopifnot(identical(a$draws, b$draws))
      stopifnot(
        abs(mean(bayes_fit_stan(z$X, z$y, .5, quick, cores = 1)$draws[, , "x"])) <
          abs(mean(a$draws[, , "x"]))
      )
    },
    "A saved fit is refused when its data or settings differ" = function() {
      stopifnot(
        identical(bayes_fingerprint(1:3, "a"), bayes_fingerprint(1:3, "a")),
        !identical(bayes_fingerprint(1:3, "a"), bayes_fingerprint(1:4, "a"))
      )
      bayes_fails(
        bayes_check_saved(list(fingerprint = "old"), "new", "core_4 weak"),
        "run --mode=full"
      )
    }
  )
}

bayes_result_cases <- function(root, result, data, config) {
  s <- config$settings
  out <- file.path(root, "outputs/bayesian")
  read <- function(name) {
    utils::read.csv(file.path(out, paste0(name, ".csv")), stringsAsFactors = FALSE)
  }
  text <- function(p) paste(readLines(file.path(root, p), warn = FALSE), collapse = "\n")
  loss <- function(y, p) -mean(ifelse(y == 1, log(p), log(1 - p)))
  pred <- result$predictions
  list(
    "Sample, unused training and validation records never overlap" = function() {
      ids <- lapply(data[c("sample", "unused_training", "validation")], `[[`, "student_id")
      stopifnot(lengths(ids) == c(10000L, 18173L, 6036L), !anyDuplicated(unlist(ids)))
      split <- utils::read.csv(
        file.path(root, "outputs/models/split_manifest.csv"),
        stringsAsFactors = FALSE
      )
      stopifnot(
        setequal(c(ids$sample, ids$unused_training), split$student_id[split$partition == "train"]),
        !length(intersect(unlist(ids), split$student_id[split$partition == "test"]))
      )
    },
    "All six main fits converge, rechecked from the saved draws" = function() {
      stopifnot(length(result$fits) == 6L)
      for (f in result$fits) {
        stopifnot(f$gate$passed, dim(f$draws)[2] == 4L, sum(f$chains$divergent) == 0)
        rhat <- apply(f$draws, 3, posterior::rhat)
        ess <- apply(f$draws, 3, posterior::ess_bulk)
        stopifnot(max(rhat) <= 1.01, min(ess) >= 400)
        bayes_close(max(rhat), max(f$parameters$rhat))
      }
    },
    "Bayesian and matched classical models use the same rows and columns" = function() {
      for (set in names(config$predictors)) {
        names_glm <- names(result$glm[[paste(set, "glm_matched")]]$coefficients)
        for (prior in c("weak", "tight", "wide")) {
          stopifnot(identical(dimnames(result$fits[[paste(set, prior)]]$draws)[[3]], names_glm))
        }
        stopifnot(identical(result$recipes[[set]]$training_ids, data$sample$student_id))
      }
    },
    "Every evaluation record has one probability per model" = function() {
      key <- paste(pred$predictors, pred$model, pred$evaluation)
      size <- table(key)
      stopifnot(
        length(size) == 18L,
        all(size[grepl("validation$", names(size))] == 6036L),
        all(size[grepl("unused_training$", names(size))] == 18173L)
      )
      stopifnot(
        !anyDuplicated(paste(key, pred$student_id)),
        all(pred$probability > 0 & pred$probability < 1)
      )
      b <- pred[grepl("^bayes", pred$model), ]
      stopifnot(all(b$low <= b$probability & b$probability <= b$high))
    },
    "Full-data classical model reproduces the Phase 4 validation log-loss" = function() {
      saved <- utils::read.csv(file.path(root, "outputs/models/calibration_comparison.csv"))
      m <- result$metrics
      bayes_close(
        m$log_loss[m$predictors == "full_36" & m$model == "glm_full"],
        saved$log_loss[saved$method == "uncalibrated"]
      )
    },
    "Exported metrics equal a direct calculation from the predictions" = function() {
      m <- read("metrics")
      for (i in seq_len(nrow(m))) {
        v <- pred[
          pred$predictors == m$predictors[i] & pred$model == m$model[i] & pred$evaluation == m$evaluation[i],

        ]
        bayes_close(m$log_loss[i], loss(v$actual, v$probability))
        bayes_close(m$brier[i], mean((v$probability - v$actual)^2))
      }
    },
    "Verdicts follow the frozen 1% rule" = function() {
      v <- read("comparison")
      m <- read("metrics")
      get <- function(set, model, e) {
        m$log_loss[m$predictors == set & m$model == model & m$evaluation == e]
      }
      stopifnot(nrow(v) == 6L)
      for (i in seq_len(nrow(v))) {
        change <- vapply(
          c("validation", "unused_training"),
          function(e) {
            get(v$predictors[i], v$model[i], e) / get(v$predictors[i], "glm_matched", e) - 1
          },
          numeric(1)
        )
        bayes_close(c(v$validation_change[i], v$unused_training_change[i]), change, 1e-6)
        expected <- if (all(change <= -.01)) {
          "better"
        } else if (all(change >= .01)) {
          "worse"
        } else if (all(abs(change) < .01)) {
          "practically similar"
        } else {
          "mixed"
        }
        stopifnot(v$verdict[i] == expected)
      }
    },
    "Coefficient table matches the saved draws and classical fit" = function() {
      z <- read("coefficients")
      draws <- result$fits[["core_4 weak"]]$draws
      g <- result$glm[["core_4 glm_matched"]]
      stopifnot(identical(z$term, names(g$coefficients)))
      bayes_close(z$bayes_mean, apply(draws, 3, mean), 1e-6)
      bayes_close(z$bayes_low, apply(draws, 3, stats::quantile, .025), 1e-6)
      bayes_close(z$glm_estimate, g$coefficients, 1e-6)
    },
    "Posterior predictive table covers all sampled records in each grouping" = function() {
      z <- read("posterior_predictive")
      size <- tapply(z$n, paste(z$predictors, z$variable), sum)
      stopifnot(length(size) == 6L, all(size == 10000L))
      rate <- z$observed[z$variable == "overall"]
      bayes_close(rate, rep(mean(data$sample$pass_status == "Fail"), 2))
    },
    "Small-sample study has 20 samples per size and model" = function() {
      z <- read("small_sample")
      stopifnot(
        all(table(z$n, z$model) == 20L), setequal(z$n, c(100, 250, 1000)),
        all(is.finite(z$log_loss))
      )
    },
    "Repeat study uses 200 new samples and the report states its verdict" = function() {
      z <- read("small_repeat")
      stopifnot(
        all(table(z$model) == 200L), all(z$n == 100), !any(z$replicate %in% 1:20),
        all(is.finite(z$log_loss))
      )
      say <- bayes_repeat_sentence(result$repeat_summary)
      stopifnot(grepl(say, text("reports/bayesian_report.md"), fixed = TRUE))
    },
    "Report discloses that the frozen separation limit missed near-zero classical risks" = function() {
      z <- read("small_summary")
      r <- text("reports/bayesian_report.md")
      missed <- z[z$near_zero_risk > z$separated, ]
      stopifnot(!nrow(missed) || grepl("added after seeing the results", r))
    },
    "Report states scope, synthetic data and unused test set" = function() {
      r <- text("reports/bayesian_report.md")
      stopifnot(
        grepl("synthetic", r, ignore.case = TRUE),
        grepl("test partition was already used", r),
        grepl("Naive Bayes was not fitted", r),
        !grepl("\\bNA\\b|NaN|-0[.]0+\\b", r)
      )
      v <- read("comparison")
      for (x in v$verdict) stopifnot(grepl(x, r, fixed = TRUE))
    },
    "Protocol files still match their frozen hashes" = function() {
      stopifnot(identical(bayes_config(root)$settings, s))
    }
  )
}
