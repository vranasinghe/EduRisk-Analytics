inference_test_cases <- function(root, full, u, registry, a) {
  close <- function(x, y, tol = 1e-7) {
    stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = tol)))
  }
  pick <- function(id, scenario = "available_case", scope = "primary") {
    a$results[
      a$results$id == id & a$results$scenario == scenario & a$results$scope == scope, , drop = FALSE
    ]
  }
  list(
    "Frozen registry matches code and records exploratory origin" = function() {
      stopifnot(
        identical(registry, inference_registry()),
        !anyDuplicated(registry$id),
        all(grepl("Exploratory retrospective", registry$origin)),
        all(nzchar(registry$H0)),
        all(nzchar(registry$estimand))
      )
    },
    "All registry hypotheses execute in all four scenarios" = function() {
      for (s in unique(a$results$scenario)) {
        stopifnot(setequal(registry$id, a$results$id[a$results$scenario == s]))
      }
      stopifnot(length(unique(a$results$scenario)) == 4)
    },
    "Primary cohort is byte-identical to non-imputed artifact" = function() {
      stopifnot(
        identical(u, readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))),
        sum(is.na(u)) == 19608L
      )
    },
    "Meaningful None category remains observed and never missing" = function() {
      stopifnot(
        sum(u$device_availability == "None", na.rm = TRUE) > 0,
        sum(is.na(u$device_availability)) == 0
      )
    },
    "IQR boundary values are retained exactly" = function() {
      x <- c(-3, rep(0, 4), rep(2, 4), 5)
      stopifnot(all(inf_iqr_keep(x)), eda_outlier_vector(x)["outliers"] == 0)
      y <- c(-3.01, rep(0, 4), rep(2, 4), 5.01)
      stopifnot(!inf_iqr_keep(y)[1], !inf_iqr_keep(y)[10])
    },
    "Binary codes cannot be deleted by continuous IQR sensitivity" = function() {
      stopifnot(all(inf_iqr_keep(c(0, rep(1, 99)))))
      p <- inf_prepare(registry[registry$id == "P02", ], full, u, "iqr_exclusion_sensitivity")
      stopifnot(p$account$scenario_removed == 0, nlevels(p$data$a) == 2, nrow(p$data) == 40248L)
    },
    "Degenerate tables fail rather than becoming goodness-of-fit tests" = function() {
      s <- registry[registry$id == "C01", ]
      e <- tryCatch(
        inf_analyse(
          s,
          list(data = data.frame(a = factor(rep("A", 4)), y = c("X", "X", "Y", "Y"))),
          "fixture"
        ),
        error = identity
      )
      stopifnot(inherits(e, "error"), grepl("two observed groups", conditionMessage(e)))
    },
    "Available-case attendance denominator equals Phase 2 observations" = function() {
      s <- registry[registry$id == "M03", ]
      p <- inf_prepare(s, full, u, "available_case")
      expected <- sum(u$family_income %in% c("High", "Low") & !is.na(u$attendance_percentage))
      stopifnot(p$account$n_used == expected, p$account$scenario_removed == 0)
    },
    "Primary analysis never removes IQR flags" = function() {
      stopifnot(all(a$accounting$scenario_removed[a$accounting$scenario == "available_case"] == 0))
    },
    "Every exclusion is accounted for without silent deletion" = function() {
      z <- a$accounting
      stopifnot(
        all(z$n_total == z$n_used + z$scenario_removed + z$restriction_removed + z$missing_removed),
        all(z$n_used > 0)
      )
    },
    "Six-field complete sensitivity uses 24182 undergraduates" = function() {
      p <- inf_prepare(registry[registry$id == "M04", ], full, u, "six_field_complete")
      stopifnot(p$account$n_used == 24182L)
    },
    "Welch practice difference CI and p reproduce direct stats call" = function() {
      x <- u$practice_tests_completed[u$pass_status == "Fail"]
      y <- u$practice_tests_completed[u$pass_status == "Pass"]
      tt <- stats::t.test(x, y)
      z <- pick("M04")
      close(z$effect, mean(x) - mean(y))
      close(c(z$conf_low, z$conf_high), tt$conf.int)
      close(z$p_value, tt$p.value)
    },
    "Mean contrast orientation is consistent with named first group" = function() {
      z <- pick("M03")
      x <- u$attendance_percentage[u$family_income == "High"]
      y <- u$attendance_percentage[u$family_income == "Low"]
      close(z$effect, mean(x, na.rm = TRUE) - mean(y, na.rm = TRUE))
      stopifnot(z$effect > 0)
    },
    "Female Male historical contrast and all-gender test coexist" = function() {
      g <- a$groups[a$groups$id == "M02" & a$groups$scenario == "available_case", ]
      h <- a$groups[a$groups$id == "A04" & a$groups$scenario == "available_case", ]
      stopifnot(!"Other" %in% g$group, "Other" %in% h$group, sum(h$n) == 40248L)
    },
    "Failure rather than pass defines internet risk difference" = function() {
      x <- sapply(c(1, 0), function(g) sum(u$internet_access == g & u$pass_status == "Fail"))
      n <- sapply(c(1, 0), function(g) sum(u$internet_access == g))
      close(pick("P02")$effect, diff(rev(x / n)))
      stopifnot(pick("P02")$effect < 0)
    },
    "Wilson interval agrees with uncorrected single proportion score interval" = function() {
      tt <- stats::prop.test(30, 100, correct = FALSE)
      close(inf_wilson(30, 100), tt$conf.int)
    },
    "Newcombe difference interval has antisymmetric orientation" = function() {
      x <- inf_risk_difference(c(30, 10), c(100, 80))
      y <- inf_risk_difference(c(10, 30), c(80, 100))
      close(x, c(-y[1], -y[3], -y[2]))
      stopifnot(x[2] < x[1], x[1] < x[3])
    },
    "Geography remains a three-group omnibus with two df" = function() {
      z <- pick("P01")
      stopifnot(z$df1 == 2, z$effect_label == "Cramer V (uncorrected)")
      g <- a$groups[a$groups$id == "P01" & a$groups$scenario == "available_case", ]
      stopifnot(nrow(g) == 3)
    },
    "Expected counts and residuals reproduce independent contingency calculation" = function() {
      d <- a$cells[a$cells$id == "C02" & a$cells$scenario == "available_case", ]
      tt <- stats::chisq.test(table(factor(u$school_type), u$pass_status))
      close(d$expected, as.vector(tt$expected))
      close(d$standardized_residual, as.vector(tt$stdres))
      close(sum(d$observed), 40248)
    },
    "Cramer V is bounded and chi-square inversion is numerically valid" = function() {
      z <- a$results[a$results$effect_label == "Cramer V (uncorrected)", ]
      ok <- z$ci_status == "available"
      stopifnot(
        all(z$effect >= 0 & z$effect <= 1),
        all(z$conf_low[ok] >= 0 & z$conf_high[ok] <= 1),
        all(z$conf_low[ok] <= z$effect[ok] & z$effect[ok] <= z$conf_high[ok]),
        all(is.na(z$conf_low[!ok]) & is.na(z$conf_high[!ok])),
        all(nzchar(z$ci_reason[!ok]))
      )
      ci <- inf_ncp_ci(12, 2)
      close(stats::pchisq(12, 2, ncp = ci[2]), .025)
    },
    "Sparse contingency alternative is seeded and restores caller RNG" = function() {
      s <- registry[registry$id == "C01", ]
      d <- data.frame(
        a = factor(rep(c("A", "B"), each = 6)),
        y = rep(c("X", "X", "X", "Y", "Y", "Z"), 2)
      )
      set.seed(919)
      before <- get(".Random.seed", .GlobalEnv)
      x <- inf_analyse(s, list(data = d), "fixture")
      stopifnot(
        identical(before, get(".Random.seed", .GlobalEnv)),
        grepl("Monte Carlo", x$results$method)
      )
      y <- inf_analyse(s, list(data = d), "fixture")
      close(x$results$p_value, y$results$p_value)
    },
    "F inversion handles null boundary and upper tail" = function() {
      ci <- inf_ncp_ci(.1, 2, 100)
      stopifnot(ci[1] == 0)
      ci <- inf_ncp_ci(10, 2, 100)
      close(stats::pf(10, 2, 100, ncp = ci[2]), .025)
    },
    "Levene equivalent uses median-centred deviations" = function() {
      d <- data.frame(y = u$exam_score, a = factor(u$family_income))
      d$dev <- abs(d$y - ave(d$y, d$a, FUN = stats::median))
      tt <- stats::anova(stats::lm(dev ~ a, data = d))
      close(pick("L01")$statistic, tt$`F value`[1])
      close(pick("L01")$p_value, tt$`Pr(>F)`[1])
    },
    "Difficulty ANOVA matches direct F and partial eta-squared" = function() {
      fit <- stats::lm(exam_score ~ factor(exam_difficulty), data = u)
      an <- stats::anova(fit)
      z <- pick("A01")
      close(z$statistic, an$`F value`[1])
      close(z$effect, an$`Sum Sq`[1] / sum(an$`Sum Sq`))
    },
    "Tukey differences and simultaneous intervals match stats" = function() {
      p <- inf_prepare(registry[registry$id == "A01", ], full, u, "available_case")
      tt <- stats::TukeyHSD(stats::aov(y ~ a, data = p$data))$a
      z <- a$posthoc[a$posthoc$method == "Tukey-Kramer difficulty", ]
      close(z$estimate, tt[, 1])
      close(z$conf_low, tt[, 2])
      close(z$conf_high, tt[, 3])
    },
    "Welch posthoc differences agree with named direction and Tukey estimates" = function() {
      z <- a$posthoc
      close(
        z$estimate[z$method == "Tukey-Kramer difficulty"],
        z$estimate[z$method == "Pairwise Welch difficulty"]
      )
    },
    "Legacy binning is exactly original cut x three semantics" = function() {
      for (v in c("stress_level", "exam_anxiety_level", "time_management_score")) {
        x <- u[[v]]
        stopifnot(identical(as.integer(inf_bin(x)$value), as.integer(cut(x, 3))))
      }
    },
    "Factorial main-effect tests are order-invariant additive comparisons" = function() {
      d <- inf_prepare(registry[registry$id == "F01", ], full, u, "available_case")$data
      tt <- stats::anova(stats::lm(y ~ b, data = d), stats::lm(y ~ b + a, data = d))
      z <- pick("F01")
      close(z$statistic[z$term == "a"], tt$F[2])
    },
    "HC3 covariance agrees with independently assembled sandwich" = function() {
      d <- data.frame(x = 1:12, y = c(1, 2, 1, 5, 4, 8, 2, 9, 14, 7, 15, 10))
      fit <- stats::lm(y ~ x, d)
      X <- cbind(1, d$x)
      inv <- solve(t(X) %*% X)
      h <- rowSums((X %*% inv) * X)
      w <- as.vector((d$y - X %*% stats::coef(fit)) / (1 - h))^2
      V <- inv %*% t(X) %*% diag(w) %*% X %*% inv
      close(inf_hc3(fit, 2)$vcov, V)
    },
    "Continuous interactions keep original continuous scales centred" = function() {
      p <- inf_prepare(registry[registry$id == "S02", ], full, u, "available_case")$data
      stopifnot(is.numeric(p$a), is.numeric(p$b))
      close(mean(p$a), 0)
      close(mean(p$b), 0)
      stopifnot(nrow(a$coefficients) > 0, all(is.finite(a$coefficients$conf_low)))
    },
    "Holm family and global adjustments match independent p.adjust" = function() {
      z <- a$results
      for (s in unique(z$scenario)) {
        for (scope in unique(z$scope)) {
          idx <- which(z$scenario == s & z$scope == scope)
          close(z$p_holm_global[idx], stats::p.adjust(z$p_value[idx], "holm"))
          for (f in unique(z$family[idx])) {
            ii <- idx[z$family[idx] == f]
            close(z$p_holm_family[ii], stats::p.adjust(z$p_value[ii], "holm"))
          }
        }
      }
    },
    "Primary effect confidence intervals are finite and bounded where appropriate" = function() {
      z <- a$results[a$results$scope == "primary", ]
      ok <- z$ci_status == "available"
      stopifnot(
        all(is.finite(z$conf_low[ok])),
        all(is.finite(z$conf_high[ok])),
        all(z$conf_low[ok] <= z$conf_high[ok]),
        all(z$ci_status[!ok] == "unavailable"),
        all(is.na(z$conf_low[!ok]) & is.na(z$conf_high[!ok])),
        all(z$id[!ok] == "C07"),
        all(grepl("upper-endpoint root", z$ci_reason[!ok]))
      )
      e <- z[z$effect_label == "Partial eta squared", ]
      stopifnot(all(e$effect >= 0 & e$effect <= 1), all(e$conf_high <= 1))
    },
    "Missing attendance worst-case bounds obey source range" = function() {
      z <- a$bounds
      stopifnot(
        all(z$lower_mean >= 40), all(z$upper_mean <= 100), all(z$lower_mean <= z$upper_mean),
        all(z$missing > 0)
      )
    },
    "All original inference methods retained with explicit replacement evidence" = function() {
      stopifnot(
        all(
          c(
            "welch", "proportion", "chi", "levene", "oneway", "factorial", "binned_factorial",
            "continuous"
          ) %in% registry$kind
        ),
        nrow(a$legacy) > 0,
        any(grepl("Welch one-way", a$results$method))
      )
    },
    "No Phase 4 operations in inference source modules" = function() {
      text <- paste(readLines(file.path(root, "R/04_statistical_inference.R")), collapse = "\n")
      stopifnot(
        !grepl(
          "train_test_split|initial_split|stan_glm|prcomp|stepAIC|fit_preprocessor|glm\\(",
          text
        )
      )
    },
    "Exported inference results equal computed data" = function() {
      z <- utils::read.csv(file.path(root, "outputs/inference/statistical_inference_results.csv"))
      close(z$effect, a$results$effect)
      close(z$p_holm_family, a$results$p_holm_family)
      stopifnot(all(z$synthetic))
    }
  )
}
