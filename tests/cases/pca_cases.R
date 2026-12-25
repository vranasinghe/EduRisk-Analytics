# Phase 7 (PCA) cases. Fixtures use training-partition rows only; no test-partition record is read
# here.
pca_close <- function(x, y, tol = 1e-7) {
  stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = tol)))
}

pca_fails <- function(expr) {
  e <- tryCatch({
    force(expr)
    NULL
  }, error = identity)
  stopifnot(inherits(e, "error"))
  # A missing function must never count as the expected validation error.
  stopifnot(!grepl("could not find function", conditionMessage(e), fixed = TRUE))
}

pca_fixture_cases <- function(root, training, config) {
  d <- training[seq_len(400), ]
  features <- config$features$primary_11
  settings <- config$settings
  fitted <- function() pca_fit(d, features, d$student_id)
  # Known spectrum: variance shares 50%, 30%, 15%, 5%.
  spectrum <- structure(
    list(cumulative = c(.50, .80, .95, 1), features = letters[1:4]),
    class = "phase7_pca"
  )

  list(
    "Frozen protocol gives eleven primary and seventeen wide eligible features" = function() {
      stopifnot(
        length(features) == 11L,
        length(config$features$wide_17) == 17L,
        all(features %in% config$features$wide_17)
      )
      eligible <- predictive_contract()
      stopifnot(
        all(config$features$wide_17 %in% eligible$variable[eligible$retrospective_eligible])
      )
    },
    "Development data drops every test-partition record" = function() {
      u <- data.frame(student_id = paste0("s", 1:6), exam_score = 1:6)
      split <- data.frame(
        student_id = u$student_id,
        partition = c("train", "test", "validation", "train", "test", "train")
      )
      dev <- pca_development_data(u, split)
      stopifnot(identical(names(dev), c("training", "validation")))
      stopifnot(
        identical(dev$training$student_id, c("s1", "s4", "s6")),
        identical(dev$validation$student_id, "s3")
      )
    },
    "Development data rejects a split that does not match the cohort" = function() {
      u <- data.frame(student_id = c("a", "b"))
      pca_fails(
        pca_development_data(
          u,
          data.frame(student_id = c("b", "a"), partition = c("train", "test"))
        )
      )
    },
    "Loadings are orthonormal and eigenvalues sum to the number of features" = function() {
      p <- fitted()
      pca_close(crossprod(p$rotation), diag(11))
      pca_close(sum(p$eigenvalues), 11)
      pca_close(sum(p$explained), 1)
      stopifnot(all(diff(p$eigenvalues) <= 1e-12))
    },
    "Training scores are uncorrelated with variances equal to eigenvalues" = function() {
      p <- fitted()
      pca_close(stats::cov(pca_transform(p, d)), diag(p$eigenvalues), 1e-6)
    },
    "Loadings and eigenvalues match an independent correlation eigen-decomposition" = function() {
      p <- fitted()
      x <- vapply(
        features,
        function(n) {
          v <- d[[n]]
          v[is.na(v)] <- stats::median(v, na.rm = TRUE)
          as.numeric(v)
        },
        numeric(nrow(d))
      )
      e <- eigen(stats::cor(x), symmetric = TRUE)
      pca_close(p$eigenvalues, e$values)
      pca_close(abs(p$rotation), abs(e$vectors), 1e-6)
    },
    "Imputation centring and scaling come from training rows only" = function() {
      p <- fitted()
      shifted <- d
      shifted$previous_exam_score <- 100
      shifted$attendance_percentage <- NA_real_
      s <- pca_transform(p, shifted)
      z <- vapply(
        features,
        function(n) {
          train <- d[[n]]
          m <- stats::median(train, na.rm = TRUE)
          train[is.na(train)] <- m
          v <- shifted[[n]]
          v[is.na(v)] <- m
          (v - mean(train)) / stats::sd(train)
        },
        numeric(nrow(d))
      )
      pca_close(s, z %*% p$rotation)
    },
    "Component signs are deterministic and orient the largest loading positive" = function() {
      p <- fitted()
      largest <- apply(p$rotation, 2, function(v) v[which.max(abs(v))])
      stopifnot(all(largest > 0))
      reversed <- d[rev(seq_len(nrow(d))), ]
      pca_close(p$rotation, pca_fit(reversed, features, reversed$student_id)$rotation, 1e-6)
    },
    "Targets identifiers post-exam and categorical fields are rejected" = function() {
      for (bad in c("exam_score", "student_id", "questions_correct", "gender")) {
        pca_fails(pca_fit(d, c("sleep_hours", bad), d$student_id))
      }
    },
    "Constant training features are rejected instead of dividing by zero" = function() {
      constant <- d
      constant$sleep_hours <- 7
      pca_fails(pca_fit(constant, features, constant$student_id))
    },
    "Fixed variants keep two and five components" = function() {
      p <- fitted()
      stopifnot(
        pca_choose_k(p, "pca_2") == 2L, pca_choose_k(p, "pca_5") == 5L,
        pca_choose_k(p, "pca_all") == 11L
      )
    },
    "Variance variants keep the smallest sufficient number of components" = function() {
      stopifnot(pca_choose_k(spectrum, "pca_80") == 2L, pca_choose_k(spectrum, "pca_95") == 3L)
    },
    "Unknown variants are rejected" = function() pca_fails(pca_choose_k(fitted(), "pca_banana")),
    "All components reproduce original-feature predictions for both outcomes" = function() {
      p <- fitted()
      for (kind in c("regression", "classification")) {
        a <- pca_predict(pca_fit_variant(p, d, kind, "original"), training[401:600, ])
        b <- pca_predict(pca_fit_variant(p, d, kind, "pca_all"), training[401:600, ])
        pca_close(a, b, 1e-6)
      }
    },
    "Regression predicts unscaled marks and classification predicts P(Fail)" = function() {
      p <- fitted()
      m <- pca_fit_variant(p, d, "regression", "pca_2")
      pca_close(mean(pca_predict(m, d)), mean(d$exam_score))
      m <- pca_fit_variant(p, d, "classification", "pca_2")
      pca_close(mean(pca_predict(m, d)), mean(d$pass_status == "Fail"), 1e-6)
    },
    "Variant models reject training rows that differ from the PCA rows" = function() {
      pca_fails(pca_fit_variant(fitted(), d[-1, ], "regression", "pca_2"))
    },
    "Verdict follows the frozen one percent rule at its boundaries" = function() {
      stopifnot(pca_verdict(-.02, -.01, .01) == "better", pca_verdict(.01, .30, .01) == "worse")
      stopifnot(pca_verdict(.009, -.009, .01) == "practically similar")
      stopifnot(pca_verdict(.02, .001, .01) == "mixed", pca_verdict(-.02, .02, .01) == "mixed")
    },
    "Component labels come from the loadings they describe" = function() {
      r <- matrix(
        c(.9, .1, -.45, .2, .95, .1),
        3,
        dimnames = list(c("stress_level", "sleep_hours", "age"), c("PC1", "PC2"))
      )
      l <- pca_component_labels(r, .40)
      stopifnot(identical(l, c(PC1 = "+stress_level, -age", PC2 = "+sleep_hours")))
      stopifnot(pca_component_labels(r[, 1, drop = FALSE], .99) == "no loading reaches 0.99")
    },
    "Stability ignores sign flips and detects swapped components" = function() {
      r <- diag(3)
      flipped <- r %*% diag(c(-1, 1, -1))
      swapped <- r[, c(2, 1, 3)]
      s <- pca_stability(r, list(flipped, swapped))
      pca_close(s$same_position[s$fold == 1], c(1, 1, 1))
      pca_close(s$same_position[s$fold == 2], c(0, 0, 1))
      pca_close(s$best_match[s$fold == 2], c(1, 1, 1))
      stopifnot(identical(s$best_match_component[s$fold == 2], c(2L, 1L, 3L)))
    },
    "Parallel analysis finds one planted factor and none in noise" = function() {
      made <- inf_seed(5, function() {
        f <- stats::rnorm(500)
        list(
          factor = vapply(1:6, function(i) f + stats::rnorm(500), numeric(500)),
          noise = matrix(stats::rnorm(3000), 500)
        )
      })
      stopifnot(pca_parallel_analysis(made$factor, 50, .95, 1)$retained[1] == 1L)
      stopifnot(pca_parallel_analysis(made$noise, 50, .95, 1)$retained[1] <= 1L)
    },
    "Seeded procedures repeat exactly and restore the random state" = function() {
      set.seed(3)
      before <- get(".Random.seed", .GlobalEnv)
      x <- as.matrix(d[, c("sleep_hours", "study_hours_per_day", "stress_level")])
      stopifnot(identical(pca_parallel_analysis(x, 5, .95, 9), pca_parallel_analysis(x, 5, .95, 9)))
      # R's interpreted and compiled square roots can differ in the 16th digit, so the repeat is
      # compared to 12 digits. Another seed must give another interval.
      b <- function(seed) {
        guess <- d$previous_exam_score
        unlist(pca_bootstrap_difference(d$exam_score, guess, guess + 2, "regression", 20, seed))
      }
      limits <- c("conf_low", "conf_high")
      pca_close(b(9), b(9), 1e-12)
      stopifnot(all(abs(b(9)[limits] - b(10)[limits]) > 1e-6))
      stopifnot(identical(before, get(".Random.seed", .GlobalEnv)))
    },
    "Paired bootstrap difference has the right sign and is zero for equal models" = function() {
      y <- c(10, 20, 30, 40)
      same <- pca_bootstrap_difference(y, y + 1, y + 1, "regression", 50, 1)
      pca_close(unlist(same[c("difference", "conf_low", "conf_high")]), c(0, 0, 0))
      pca_close(pca_bootstrap_difference(y, y + 1, y + 3, "regression", 50, 1)$difference, -2)
      pca_close(
        pca_bootstrap_difference(c(1, 0), c(.5, .5), c(.8, .2), "classification", 50, 1)$difference,
        log(2) + log(.8)
      )
    },
    "Report numbers never print a negative zero" = function() {
      stopifnot(identical(pca_number(c(-1e-14, 0, -.5), 4), c("0.0000", "0.0000", "-0.5000")))
    },
    "Markdown tables refuse text that would break their columns" = function() {
      stopifnot(length(pca_markdown_table(data.frame(a = 1:2, b = 3:4))) == 4L)
      pca_fails(pca_markdown_table(data.frame(`|x|` = 1, check.names = FALSE)))
      pca_fails(pca_markdown_table(data.frame(a = "x|y")))
    },
    "Plot labels are spread to a minimum gap without changing their order" = function() {
      y <- c(3.0, 2.9, 0, 2.95)
      s <- pca_spread(y, .4)
      stopifnot(
        identical(order(s), order(y)), all(diff(sort(s)) >= .4 - 1e-9),
        abs(mean(s[-3]) - mean(y[-3])) < .2
      )
      pca_close(pca_spread(c(1, 5), .4), c(1, 5))
    },
    "Comparison entry point has no argument that could receive test data" = function() {
      stopifnot(
        identical(
          names(formals(pca_compare)),
          c("training", "validation", "folds", "features", "settings")
        )
      )
    },
    "PCA module has no working-directory changes installs or typed-in component names" = function() {
      text <- paste(readLines(file.path(root, "R/09_pca.R")), collapse = "\n")
      stopifnot(
        !grepl(
          "setwd\\(|install\\.packages\\(|test_vault|Effort|Past Baseline|15\\.08|11\\.98",
          text
        )
      )
    }
  )
}

pca_result_cases <- function(root, result, training, validation, folds, config) {
  out <- file.path(root, "outputs/pca")
  split <- utils::read.csv(
    file.path(root, "outputs/models/split_manifest.csv"),
    stringsAsFactors = FALSE
  )
  test_ids <- split$student_id[split$partition == "test"]
  key <- function(z) paste(z$feature_set, z$kind, z$variant)
  oof <- base::split(result$oof, key(result$oof))
  held_out <- base::split(result$validation_predictions, key(result$validation_predictions))
  list(
    "Protocol files still match their pre-analysis hashes" = function() {
      f <- utils::read.csv(file.path(out, "protocol_freeze.csv"), stringsAsFactors = FALSE)
      stopifnot(nrow(f) == 3L, identical(unname(tools::md5sum(file.path(root, f$path))), f$md5))
    },
    "No test-partition record appears in any fit or prediction" = function() {
      used <- unique(
        c(
          result$oof$student_id,
          result$validation_predictions$student_id,
          unlist(lapply(result$fold_pca, `[[`, "training_ids")),
          unlist(lapply(result$final_pca, `[[`, "training_ids"))
        )
      )
      stopifnot(length(test_ids) == 6039L, !length(intersect(used, test_ids)))
    },
    "Folds are the frozen Phase 4 folds" = function() {
      saved <- utils::read.csv(
        file.path(root, "outputs/models/fold_manifest.csv"),
        stringsAsFactors = FALSE
      )
      stopifnot(identical(saved$student_id, folds$student_id), identical(saved$fold, folds$fold))
      for (one in oof) {
        stopifnot(identical(one$fold[match(saved$student_id, one$student_id)], saved$fold))
      }
    },
    "Each configuration predicts every training record exactly once out of fold" = function() {
      stopifnot(length(oof) == 24L)
      for (one in oof) {
        stopifnot(!anyDuplicated(one$student_id), setequal(one$student_id, training$student_id))
      }
    },
    "Every fold PCA was fitted on analysis rows only" = function() {
      for (set in names(config$features)) {
        for (f in 1:5) {
          stopifnot(
            identical(
              result$fold_pca[[paste(set, f)]]$training_ids,
              training$student_id[folds$fold != f]
            )
          )
        }
      }
    },
    "Chosen component counts are minimal for their variance target in every fold" = function() {
      z <- result$cv[
        result$cv$variant %in% c("pca_80", "pca_95") & result$cv$kind == "regression",
      ]
      for (i in seq_len(nrow(z))) {
        cumulative <- result$fold_pca[[paste(z$feature_set[i], z$fold[i])]]$cumulative
        target <- if (z$variant[i] == "pca_80") .80 else .95
        k <- z$components[i]
        stopifnot(cumulative[k] >= target, k == 1L || cumulative[k - 1L] < target)
      }
    },
    "All-component PCA reproduces the original-feature model out of fold" = function() {
      for (set in names(config$features)) {
        for (kind in c("regression", "classification")) {
          pick <- function(v) oof[[paste(set, kind, v)]]$prediction
          pca_close(pick("original"), pick("pca_all"), 1e-6)
        }
      }
    },
    "Summary metrics match independent arithmetic on saved predictions" = function() {
      s <- result$summary
      for (i in seq_len(nrow(s))) {
        v <- held_out[[key(s)[i]]]
        loss <- function(z) {
          if (s$kind[i] == "regression") {
            sqrt(mean((z$actual - z$prediction)^2))
          } else {
            -mean(ifelse(z$actual == 1, log(z$prediction), log(1 - z$prediction)))
          }
        }
        pca_close(s$validation[i], loss(v))
        pca_close(
          s$cv_mean[i],
          mean(vapply(base::split(oof[[key(s)[i]]], oof[[key(s)[i]]]$fold), loss, numeric(1)))
        )
      }
    },
    "Every verdict can be rederived from its stored relative changes" = function() {
      s <- result$summary[result$summary$variant != "original", ]
      stopifnot(
        identical(
          s$verdict,
          mapply(
            pca_verdict,
            s$cv_change,
            s$validation_change,
            MoreArgs = list(margin = .01),
            USE.NAMES = FALSE
          )
        )
      )
    },
    "Phase 4 context rows equal the frozen Phase 4 selection table" = function() {
      saved <- utils::read.csv(
        file.path(root, "outputs/models/selection.csv"),
        stringsAsFactors = FALSE
      )
      r <- result$context
      m <- match(paste(r$kind, r$configuration), paste(saved$kind, saved$configuration))
      stopifnot(!anyNA(m))
      pca_close(r$cv_mean, saved$cv_mean[m])
      pca_close(r$validation, saved$validation[m])
    },
    "Frozen Phase 4 evaluation artifacts are unchanged" = function() {
      f <- utils::read.csv(
        file.path(root, "outputs/models/evaluation_freeze.csv"),
        stringsAsFactors = FALSE
      )
      stopifnot(matches_freeze(root, f))
      r <- readRDS(file.path(root, "outputs/models/evaluation_receipt.rds"))
      stopifnot(
        r$release_count == 1L,
        identical(
          r$result_md5,
          unname(tools::md5sum(file.path(root, "outputs/models/test_evaluation.rds")))
        )
      )
    },
    "Exported tables carry the synthetic label" = function() {
      for (f in c(
          "comparison_summary", "cv_metrics", "validation_metrics", "variance_explained",
          "loadings", "stability", "context_phase4", "validation_differences"
        )) {
        z <- utils::read.csv(file.path(out, paste0(f, ".csv")))
        stopifnot(nrow(z) > 0, all(z$synthetic))
      }
    },
    "Report quotes the generated tables and never a PCA test metric" = function() {
      text <- paste(
        readLines(file.path(root, "reports/pca_report.md"), encoding = "UTF-8"),
        collapse = "\n"
      )
      s <- result$summary[result$summary$variant != "pca_all", ]
      for (v in sprintf("%.4f", c(s$cv_mean, s$validation))) stopifnot(grepl(v, text, fixed = TRUE))
      for (v in sprintf("%.2f%%", 100 * result$final_pca$primary_11$explained)) {
        stopifnot(grepl(v, text, fixed = TRUE))
      }
      stopifnot(
        grepl("synthetic", text),
        grepl("not statistical independence", text),
        !grepl("Frozen test", text)
      )
    },
    "All planned figures exist as valid PNG and PDF files" = function() {
      for (n in c("scree", "loadings", "biplot", "comparison")) {
        png <- readBin(file.path(out, "figures", paste0(n, ".png")), "raw", 8)
        pdf <- readBin(file.path(out, "figures", paste0(n, ".pdf")), "raw", 4)
        stopifnot(
          identical(png, as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))),
          identical(rawToChar(pdf), "%PDF")
        )
      }
    }
  )
}
