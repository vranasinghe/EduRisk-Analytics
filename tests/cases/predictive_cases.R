predictive_fixture_cases <- function(root, u) {
  close <- function(x, y, tol = 1e-7) {
    stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = tol)))
  }
  error <- function(expr) {
    e <- tryCatch({
      force(expr)
      NULL
    }, error = identity)
    stopifnot(inherits(e, "error"))
  }
  vars <- c("previous_exam_score", "attendance_percentage", "family_income", "device_availability")
  d <- u[seq_len(180), ]
  x <- d[, vars, drop = FALSE]
  r <- p4_fit_recipe(x, vars, d$student_id)
  list(
    "Feature manifest excludes both targets IDs and all post-exam fields" = function() {
      p <- predictive_contract()
      stopifnot(
        nrow(p) == 44, sum(p$retrospective_eligible) == 36, !any(p$strict_prospective_eligible)
      )
      bad <- c(
        "student_id", "education_level", "exam_score", "pass_status", "questions_correct",
        "questions_attempted", "performance_grade", "performance_level"
      )
      stopifnot(!any(p$retrospective_eligible[p$variable %in% bad]))
      error(p4_fit_recipe(d[, "exam_score", drop = FALSE], "exam_score", d$student_id))
    },
    "Retrospective contract makes no verified four-week timing claim" = function() {
      p <- predictive_contract()
      stopifnot(
        all(grepl("unverified", p$proposed_cutoff)),
        !any(p$availability_class == "Available before the proposed prediction date")
      )
    },
    "Stratified splitting is deterministic and restores RNG" = function() {
      set.seed(18)
      before <- get(".Random.seed", .GlobalEnv)
      a <- p4_split(d)
      stopifnot(identical(before, get(".Random.seed", .GlobalEnv)), identical(a, p4_split(d)))
    },
    "Partition IDs are disjoint and cover every fixture record" = function() {
      s <- p4_split(d)
      stopifnot(
        nrow(s) == nrow(d), !anyNA(s$partition), !anyDuplicated(s$student_id),
        setequal(s$student_id, d$student_id)
      )
      for (g in c("Fail", "Pass")) {
        idx <- d$pass_status == g
        stopifnot(
          sum(s$partition[idx] == "train") == floor(.7 * sum(idx)),
          sum(s$partition[idx] == "validation") == floor(.15 * sum(idx))
        )
      }
    },
    "CV folds are deterministic stratified training partitions" = function() {
      s <- p4_folds(d)
      stopifnot(identical(s, p4_folds(d)), !anyDuplicated(s$student_id))
      for (g in c("Fail", "Pass")) {
        counts <- table(factor(s$fold[d$pass_status == g], levels = 1:5))
        stopifnot(max(counts) - min(counts) <= 1)
      }
    },
    "Numeric imputation uses training median despite shifted evaluation data" = function() {
      v <- x
      v$attendance_percentage[] <- NA_real_
      b <- p4_bake(r, v)
      close(
        b$attendance_percentage,
        rep(stats::median(x$attendance_percentage, na.rm = TRUE), nrow(x))
      )
      stopifnot(identical(r$training_ids, d$student_id))
    },
    "Optional scaling learns only training means and SDs" = function() {
      q <- p4_fit_recipe(x, vars, d$student_id, TRUE)
      b <- p4_bake(q, x)
      close(mean(b$previous_exam_score), 0)
      close(stats::sd(b$previous_exam_score), 1)
      v <- x
      v$previous_exam_score[] <- 100
      close(
        p4_bake(q, v)$previous_exam_score,
        rep((100 - mean(x$previous_exam_score)) / stats::sd(x$previous_exam_score), nrow(v))
      )
    },
    "Default numerical predictors retain original units" = function() {
      close(p4_bake(r, x)$previous_exam_score, x$previous_exam_score)
    },
    "None remains a real category and never a missing token" = function() {
      b <- apply_preprocessor(r$base, x)
      stopifnot(all(as.character(b$device_availability[x$device_availability == "None"]) == "None"))
    },
    "Novel categories deterministically map to saved reference encoding" = function() {
      v <- x
      v$device_availability[1] <- "Future device"
      w <- v
      w$device_availability[1] <- r$categories$device_availability[1]
      close(as.matrix(p4_bake(r, v)[1, ]), as.matrix(p4_bake(r, w)[1, ]))
      stopifnot(p4_raw_encode(r, v)$device_availability__novel[1] == 1)
    },
    "Missing categories are explicit without missing encoded values" = function() {
      v <- x
      v$family_income[1] <- NA_character_
      b <- p4_bake(r, v)
      stopifnot(!anyNA(b))
      raw <- apply_preprocessor(r$base, v)
      stopifnot(as.character(raw$family_income[1]) == "..MISSING..")
    },
    "Encoded zero-variance or linearly dependent columns are removed" = function() {
      b <- p4_bake(r, x)
      stopifnot(
        all(vapply(b, function(v) length(unique(v)) > 1, logical(1))),
        qr(cbind(1, as.matrix(b)))$rank == ncol(b) + 1
      )
    },
    "All-missing numeric training predictors fail instead of borrowing a median" = function() {
      v <- x
      v$attendance_percentage[] <- NA_real_
      error(p4_fit_recipe(v, vars, d$student_id))
    },
    "Prediction schema rejects targets extras missing columns and wrong types" = function() {
      v <- x
      v$exam_score <- 1
      error(p4_bake(r, v))
      error(p4_bake(r, x[, -1]))
      v <- x
      v$previous_exam_score <- "50"
      error(p4_bake(r, v))
    },
    "Numerical bounds nonfinite values and reserved categories fail" = function() {
      v <- x
      v$previous_exam_score[1] <- 101
      error(p4_bake(r, v))
      v$previous_exam_score[1] <- Inf
      error(p4_bake(r, v))
      v <- x
      v$family_income[1] <- "..NOVEL.."
      error(p4_bake(r, v))
    },
    "Training identity validation rejects duplicate or evaluation ID ambiguity" = function() {
      error(p4_fit_recipe(x, vars, rep("same", nrow(x))))
    },
    "RMSE MAE and SSE SST R2 match hand calculations" = function() {
      m <- p4_regression_metrics(1:4, 11:14)
      close(m[c("rmse", "mae", "r2")], c(10, 10, -79))
      stopifnot(stats::cor(1:4, 11:14)^2 == 1)
    },
    "Constant assessment outcomes yield undefined R2" = function() {
      stopifnot(is.na(p4_regression_metrics(rep(4, 3), rep(3, 3))["r2"]))
    },
    "Fail event is numeric one independent of factor ordering" = function() {
      close(p4_event(factor(c("Fail", "Pass"), levels = c("Pass", "Fail"))), c(1, 0))
      fit <- stats::glm(p4_event(c("Fail", "Pass", "Fail")) ~ 1, family = stats::binomial())
      close(stats::predict(fit, type = "response"), rep(2 / 3, 3))
    },
    "Failure confusion metrics and rank AUC match a hand fixture" = function() {
      m <- p4_classification_metrics(c(1, 0, 1, 0), c(.9, .6, .4, .1))
      close(m[c("tp", "fp", "tn", "fn")], rep(1, 4))
      close(
        m[
          c("accuracy", "fail_recall", "fail_precision", "specificity", "fail_f1", "balanced_accuracy")
        ],
        rep(.5, 6)
      )
      close(m["roc_auc"], .75)
      close(m["pr_auc_average_precision"], 5 / 6)
    },
    "Tied probability AUC and average precision have correct baseline values" = function() {
      m <- p4_classification_metrics(c(1, 0, 1, 0), rep(.25, 4))
      close(m[c("roc_auc", "pr_auc_average_precision")], c(.5, .5))
      stopifnot(is.na(m["fail_precision"]), m["fail_recall"] == 0, m["fail_f1"] == 0)
    },
    "Log-loss and Brier use failure probabilities and stay finite at endpoints" = function() {
      m <- p4_classification_metrics(c(1, 0), c(.75, .25))
      close(m[c("log_loss", "brier")], c(-log(.75), .0625))
      stopifnot(is.finite(p4_classification_metrics(c(1, 0), c(0, 1))["log_loss"]))
    },
    "Perfect binned calibration fixture has intercept zero and slope one" = function() {
      y <- c(rep(1, 20), rep(0, 80), rep(1, 50), rep(0, 50), rep(1, 80), rep(0, 20))
      p <- rep(c(.2, .5, .8), each = 100)
      close(p4_calibration(y, p), c(0, 0, 1), 1e-6)
    },
    "Constant forecast calibration slope is explicitly unavailable" = function() {
      m <- p4_calibration(c(1, 0, 1, 0), rep(.5, 4))
      close(m["citl"], 0)
      stopifnot(is.na(m["slope"]))
    },
    "Reliability bin counts cover every record including probabilities zero one" = function() {
      m <- p4_reliability(c(0, 1, 0, 1), c(0, 1, .5, .5))
      stopifnot(sum(m$n) == 4, all(m$conf_low[m$n > 0] >= 0), all(m$conf_high[m$n > 0] <= 1))
    },
    "Platt calibration mapping is deterministic identity when coefficients zero one" = function() {
      close(p4_apply_calibrator(list(intercept = 0, slope = 1), c(.1, .5, .9)), c(.1, .5, .9))
    },
    "Backward cached AIC agrees with MASS stepAIC on independent fixtures" = function() {
      require_project_package("MASS")
      for (seed in 1:3) {
        fixture <- p4_seed(seed, function() {
          X <- data.frame(x = rnorm(120), z = rnorm(120), w = rnorm(120), q = rnorm(120))
          list(X = X, y = 20 + 4 * X$x + 2 * X$z + rnorm(120))
        })
        a <- p4_backward_aic(fixture$X, fixture$y)
        fit <- stats::lm(fixture$y ~ ., data = fixture$X)
        reference <- MASS::stepAIC(fit, direction = "backward", trace = FALSE)
        stopifnot(setequal(a$columns, attr(stats::terms(reference), "term.labels")))
        close(tail(a$trace$aic_extract, 1), stats::extractAIC(reference)[2], 1e-6)
      }
    },
    "Stepwise trace never increases the training-only AIC criterion" = function() {
      b <- p4_bake(r, x)
      s <- p4_backward_aic(b, d$exam_score)
      stopifnot(all(diff(s$trace$aic_extract) < 0), all(s$columns %in% names(b)))
    },
    "Mean and prevalence baselines learn only supplied training responses" = function() {
      m <- p4_fit_candidate(d, vars, "regression", "mean")
      p <- p4_predict(m, d[, m$recipe$predictors, drop = FALSE])
      close(p, rep(mean(d$exam_score), nrow(d)))
      m <- p4_fit_candidate(d, vars, "classification", "majority")
      close(
        p4_predict(m, d[, m$recipe$predictors, drop = FALSE]),
        rep(mean(d$pass_status == "Fail"), nrow(d))
      )
    },
    "Regression response is never standardized or changed" = function() {
      m <- p4_fit_candidate(d, vars, "regression", "full")
      close(m$fit$model$.outcome, d$exam_score)
      stopifnot(m$target_units == "marks")
    },
    "Saved-model round-trip reproduces score intervals and failure risks" = function() {
      for (kind in c("regression", "classification")) {
        m <- p4_fit_candidate(d, vars, kind, "full")
        f <- tempfile(fileext = ".rds")
        saveRDS(m, f)
        q <- readRDS(f)
        unlink(f)
        xx <- d[, m$recipe$predictors, drop = FALSE]
        close(p4_predict(m, xx), p4_predict(q, xx))
        if (kind == "regression") {
          pi <- predict_exam_score(q, xx)
          stopifnot(all(pi$lower <= pi$estimate), all(pi$upper >= pi$estimate))
        } else {
          stopifnot(all(predict_failure_probability(q, xx) >= 0))
        }
      }
    },
    "Model selection signature cannot receive the test vault" = function() {
      stopifnot(
        identical(
          names(formals(p4_develop)),
          c("training", "validation", "predictors", "folds", "settings")
        )
      )
    },
    "Predictive modules never hardcode working directories or install packages" = function() {
      f <- list.files(file.path(root, "R"), pattern = "^predictive_.*[.]R$", full.names = TRUE)
      text <- paste(unlist(lapply(f, readLines)), collapse = "\n")
      stopifnot(!grepl("setwd\\(|install.packages\\(|stan_glm\\(|prcomp\\(", text))
    },
    "Bootstrap is seeded and restores RNG without refitting" = function() {
      set.seed(11)
      s <- get(".Random.seed", .GlobalEnv)
      a <- p4_bootstrap(1:10, (1:10) + .5, "regression", B = 20)
      b <- p4_bootstrap(1:10, (1:10) + .5, "regression", B = 20)
      stopifnot(identical(a, b), identical(s, get(".Random.seed", .GlobalEnv)))
      close(a$estimate[a$metric == "rmse"], .5)
    }
  )
}

predictive_integration_cases <- function(root, u, split, training, validation, developed, folds) {
  list(
    "Production split covers all 40248 undergraduates with no overlap" = function() {
      stopifnot(
        nrow(split) == 40248L,
        identical(split$student_id, u$student_id),
        !anyDuplicated(split$student_id)
      )
      for (a in c("train", "validation", "test")) {
        for (b in setdiff(c("train", "validation", "test"), a)) {
          stopifnot(
            !length(
              intersect(
                split$student_id[split$partition == a], split$student_id[split$partition == b]
              )
            )
          )
        }
      }
    },
    "Production split and fold assignments reproduce exactly" = function() {
      stopifnot(identical(split, p4_split(u)), identical(folds, p4_folds(training)))
    },
    "All fold recipes match analysis IDs and exclude assessment validation test" = function() {
      for (key in names(developed$cv$recipes)) {
        f <- as.integer(tail(strsplit(key, "_", fixed = TRUE)[[1]], 1))
        ids <- developed$cv$recipes[[key]]$training_ids
        stopifnot(
          identical(ids, training$student_id[folds$fold != f]),
          !length(intersect(ids, training$student_id[folds$fold == f])),
          !length(intersect(ids, validation$student_id)),
          !length(intersect(ids, split$student_id[split$partition == "test"]))
        )
      }
    },
    "All models have one out-of-fold prediction per training ID" = function() {
      o <- developed$cv$oof
      for (kind in unique(o$kind)) {
        for (config in unique(o$configuration[o$kind == kind])) {
          d <- o[o$kind == kind & o$configuration == config, ]
          stopifnot(
            nrow(d) == nrow(training),
            !anyDuplicated(d$student_id),
            setequal(d$student_id, training$student_id)
          )
        }
      }
    },
    "Final preprocessing and models use training IDs only" = function() {
      for (m in list(developed$final_regression, developed$final_classification)) {
        stopifnot(
          identical(m$recipe$training_ids, training$student_id),
          identical(m$training_ids, training$student_id)
        )
      }
    },
    "Selected configurations minimize the frozen CV validation criterion" = function() {
      for (kind in c("regression", "classification")) {
        z <- developed$selection[developed$selection$kind == kind, ]
        chosen <- developed$models[[paste0(kind, "_chosen")]]
        stopifnot(z$configuration[which.min(z$criterion)] == chosen)
      }
    },
    "Calibration fit uses training OOF labels and validation selection only" = function() {
      c <- developed$calibration_candidate
      if (!is.null(c)) {
        stopifnot(
          setequal(c$training_ids, training$student_id),
          !length(intersect(c$training_ids, validation$student_id))
        )
      }
      z <- developed$calibration_comparison
      stopifnot(sum(z$chosen) == 1)
      if (z$chosen[2]) stopifnot(z$log_loss[2] < z$log_loss[1], z$brier[2] <= z$brier[1])
    },
    "Final model artifact serialization reproduces validation predictions" = function() {
      for (n in c("linear_model", "logistic_model")) {
        m <- readRDS(file.path(root, "outputs/models", paste0(n, ".rds")))
        xx <- validation[, m$recipe$predictors, drop = FALSE]
        p <- if (n == "linear_model") {
          predict_exam_score(m, xx, FALSE)
        } else {
          predict_failure_probability(m, xx)
        }
        ref <- if (n == "linear_model") {
          predict_exam_score(developed$final_regression, xx, FALSE)
        } else {
          predict_failure_probability(developed$final_classification, xx)
        }
        stopifnot(identical(p, ref))
      }
    },
    "CV stepwise selection and recipe lineage never include evaluation IDs" = function() {
      z <- developed$cv$audit
      stopifnot(
        all(z$preprocessing_training_ids_match),
        all(z$assessment_overlap == 0),
        length(unique(developed$cv$stepwise_trace$fold)) == 5
      )
    },
    "Selection and final feature contract hashes remain frozen" = function() {
      f <- utils::read.csv(file.path(root, "outputs/models/protocol_freeze.csv"))
      stopifnot(identical(unname(tools::md5sum(file.path(root, f$path))), f$md5))
    }
  )
}

predictive_final_cases <- function(root, evaluation, developed, validation) {
  close <- function(x, y, tol = 1e-7) {
    stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = tol)))
  }
  out <- file.path(root, "outputs/models")
  d <- evaluation$predictions
  list(
    "One completed test-release receipt is recorded before any reuse" = function() {
      r <- readRDS(file.path(out, "evaluation_receipt.rds"))
      stopifnot(
        r$status == "completed", r$release_count == 1L, !is.null(r$started_utc),
        !is.null(r$completed_utc)
      )
    },
    "Frozen model and evaluation manifests are unchanged after test assessment" = function() {
      f <- utils::read.csv(file.path(out, "evaluation_freeze.csv"))
      stopifnot(matches_freeze(root, f))
    },
    "Test prediction IDs exactly match the held-out split" = function() {
      s <- utils::read.csv(file.path(out, "split_manifest.csv"))
      stopifnot(
        identical(d$student_id, s$student_id[s$partition == "test"]),
        !anyDuplicated(d$student_id),
        nrow(d) == sum(s$partition == "test")
      )
    },
    "Final probabilities and event labels consistently use Fail" = function() {
      stopifnot(
        all(d$failure_probability >= 0 & d$failure_probability <= 1),
        all(d$predicted_status == ifelse(d$failure_probability >= .5, "Fail", "Pass")),
        all(d$synthetic)
      )
    },
    "Final regression metrics match independent arithmetic in original marks" = function() {
      r <- evaluation$regression[evaluation$regression$configuration == "selected", ]
      res <- d$exam_score - d$predicted_score
      close(r$rmse, sqrt(sum(res^2) / nrow(d)))
      close(r$mae, sum(abs(res)) / nrow(d))
      close(r$r2, 1 - sum(res^2) / sum((d$exam_score - mean(d$exam_score))^2))
      close(r$pi_coverage, mean(d$exam_score >= d$pi_lower & d$exam_score <= d$pi_upper))
    },
    "Final confusion counts and exact majority baseline are correctly oriented" = function() {
      r <- evaluation$classification[evaluation$classification$configuration == "selected", ]
      close(
        c(r$tp, r$fp, r$tn, r$fn),
        c(
          sum(d$pass_status == "Fail" & d$predicted_status == "Fail"),
          sum(d$pass_status == "Pass" & d$predicted_status == "Fail"),
          sum(d$pass_status == "Pass" & d$predicted_status == "Pass"),
          sum(d$pass_status == "Fail" & d$predicted_status == "Pass")
        )
      )
      b <- evaluation$classification[evaluation$classification$configuration == "majority", ]
      close(b$accuracy, mean(d$pass_status == "Pass"))
      close(b$roc_auc, .5)
      close(b$pr_auc_average_precision, mean(d$pass_status == "Fail"))
    },
    "Final uncertainty and reliability tables include their actual denominators" = function() {
      stopifnot(
        all(evaluation$uncertainty$B == 200), sum(evaluation$reliability$n) == nrow(d),
        evaluation$population$n == nrow(d)
      )
      close(evaluation$population$fail_prevalence, mean(d$pass_status == "Fail"))
    },
    "Rerun reuses the saved assessment without changing receipt or predictions" = function() {
      path <- file.path(out, "evaluation_receipt.rds")
      before <- unname(tools::md5sum(path))
      reused <- p4_release_test(root)
      stopifnot(identical(before, unname(tools::md5sum(path))), identical(reused, evaluation))
    },
    "All eleven scientific charts exist as valid PNG and PDF exports" = function() {
      pngs <- list.files(file.path(out, "figures"), pattern = "[.]png$", full.names = TRUE)
      stopifnot(length(pngs) == 11)
      for (p in pngs) {
        stopifnot(identical(readBin(p, "raw", 8), as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))))
        pdf <- sub("[.]png$", ".pdf", p)
        stopifnot(file.info(pdf)$size > 1000, rawToChar(readBin(pdf, "raw", 4)) == "%PDF")
      }
    },
    "Predictive artifacts never approve prospective deployment" = function() {
      for (n in c("linear_model.rds", "logistic_model.rds")) {
        m <- readRDS(file.path(out, n))
        stopifnot(
          grepl("Retrospective", m$scenario),
          isTRUE(m$synthetic),
          !any(predictive_contract()$strict_prospective_eligible)
        )
      }
    }
  )
}
