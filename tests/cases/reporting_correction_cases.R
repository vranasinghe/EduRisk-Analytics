reporting_correction_cases <- function(root, full, u, registry, a, before) {
  close <- function(x, y, tol = 1e-9) {
    stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = tol)))
  }
  z <- a$results
  list(
    "C07 has unchanged estimate and explicitly unavailable boundary interval" = function() {
      d <- z[z$id == "C07" & z$scenario == "available_case", ]
      close(d$effect, 0.00061029953088128, 1e-14)
      stopifnot(
        is.na(d$conf_low),
        is.na(d$conf_high),
        d$ci_status == "unavailable",
        grepl("upper-endpoint root", d$ci_reason)
      )
      s <- inf_result_text(d)
      stopifnot(grepl("95% CI unavailable", s), !grepl("CI \\[0, 0\\]", s))
    },
    "C07 missing root is mathematical rather than rounding" = function() {
      x <- z$statistic[z$id == "C07" & z$scenario == "available_case"]
      values <- stats::pchisq(x, 2, ncp = c(0, .01, .1, 1, 10))
      stopifnot(values[1] < .025, all(diff(values) < 0), all(is.na(inf_ncp_ci(x, 2))))
      close(stats::pchisq(x, 2), -expm1(-x / 2), 1e-14)
    },
    "Near-zero chi-square statistics cannot manufacture zero-width intervals" = function() {
      for (x in c(0, 1e-300, 1e-20, 1e-10, .001, .0372465517393911)) {
        ci <- inf_cramer_ci(x, 2, 100000)
        stopifnot(ci$status == "unavailable", all(is.na(ci$ci)), grepl("root", ci$reason))
      }
    },
    "Chi-square upper-root boundary is tested on either side" = function() {
      boundary <- stats::qchisq(.025, 2)
      below <- inf_ncp_ci(boundary * (1 - 1e-6), 2)
      above <- inf_ncp_ci(boundary * (1 + 1e-4), 2)
      stopifnot(all(is.na(below)), all(is.finite(above)), above[2] > 0)
      close(stats::pchisq(boundary * (1 + 1e-4), 2, ncp = above[2]), .025, 1e-8)
      wrapped <- inf_cramer_ci(boundary * (1 + 1e-4), 2, 100000)
      stopifnot(wrapped$status == "unavailable", grepl("plug-in", wrapped$reason))
    },
    "Ordinary chi-square inversion retains the endpoint equations" = function() {
      ci <- inf_ncp_ci(12, 2)
      close(stats::pchisq(12, 2, ncp = ci[1]), .975)
      close(stats::pchisq(12, 2, ncp = ci[2]), .025)
      v <- inf_cramer_ci(12, 2, 100)
      stopifnot(v$status == "available", v$ci[1] <= v$estimate, v$estimate <= v$ci[2])
    },
    "Valid zero lower endpoint is not confused with missing upper endpoint" = function() {
      v <- inf_cramer_ci(1, 2, 1000)
      stopifnot(v$status == "available", v$ci[1] == 0, v$ci[2] > v$estimate)
    },
    "Unavailability cannot be silently padded to contain the estimate" = function() {
      for (x in c(.0372465517393911, stats::qchisq(.025, 2) * 1.0001)) {
        v <- inf_cramer_ci(x, 2, 100000)
        stopifnot(all(is.na(v$ci)), nzchar(v$reason))
      }
    },
    "All original statistics effects p-values and multiplicity remain identical" = function() {
      cols <- c("statistic", "df1", "df2", "p_value", "effect", "p_holm_family", "p_holm_global")
      stopifnot(
        identical(before[, cols], z[, cols]), identical(before$id, z$id),
        identical(before$scenario, z$scenario), identical(before$term, z$term)
      )
    },
    "Only three previously invalid C07 intervals change numeric cells" = function() {
      changed <- which(
        (is.na(before$conf_low) != is.na(z$conf_low)) |
          (is.na(before$conf_high) != is.na(z$conf_high))
      )
      stopifnot(
        length(changed) == 3,
        all(z$id[changed] == "C07"),
        setequal(
          z$scenario[changed],
          c("available_case", "retrospective_single_imputation", "iqr_exclusion_sensitivity")
        )
      )
      keep <- setdiff(seq_len(nrow(z)), changed)
      stopifnot(
        identical(before$conf_low[keep], z$conf_low[keep]),
        identical(before$conf_high[keep], z$conf_high[keep])
      )
    },
    "Every available Cramer interval contains its unrounded point estimate" = function() {
      d <- z[z$effect_label == "Cramer V (uncorrected)", ]
      ok <- d$ci_status == "available"
      stopifnot(
        all(d$conf_low[ok] <= d$effect[ok] & d$conf_high[ok] >= d$effect[ok]),
        all(is.na(d$conf_low[!ok]) & is.na(d$conf_high[!ok])),
        all(nzchar(d$ci_reason[!ok]))
      )
    },
    "Numerical zero p-values render as inequalities and preserve raw zero" = function() {
      s <- inf_p(0)
      stopifnot(grepl("< 1e-15", s, fixed = TRUE), !grepl("= 0", s, fixed = TRUE))
      d <- z[which(z$p_value == 0)[1], ]
      stopifnot(grepl("p (unadjusted) <", inf_result_text(d), fixed = TRUE), d$p_value == 0)
    },
    "Nonzero extreme p-values retain scientific magnitude" = function() {
      s <- inf_p(1e-200)
      stopifnot(grepl("1e-200", s, fixed = TRUE), !grepl("<", s, fixed = TRUE))
      stopifnot(inf_p(1) == "p (unadjusted) = 1")
    },
    "Single-df tests omit a second unavailable df" = function() {
      d <- z[z$id == "M01" & z$scenario == "available_case", ]
      stopifnot(
        grepl("df=", inf_result_text(d), fixed = TRUE),
        !grepl("df=(", inf_result_text(d), fixed = TRUE),
        !grepl(", unavailable)", inf_result_text(d), fixed = TRUE)
      )
      f <- z[
        z$id == "F04" & z$term == "a:b" & z$scenario == "available_case" & z$scope == "primary",
      ]
      stopifnot(grepl("df=(4, 40239)", inf_result_text(f), fixed = TRUE))
    },
    "Adjusted and unadjusted probabilities have unambiguous labels" = function() {
      s <- inf_result_text(z[z$id == "P02" & z$scenario == "available_case", ])
      for (t in c("p (unadjusted)", "p (Holm-adjusted within family)", "p (Holm-adjusted globally)")) {
        stopifnot(grepl(t, s, fixed = TRUE))
      }
    },
    "Small nonzero effects never round into equality" = function() {
      for (x in c(.00061029953088128, 3.74768e-7, 1e-200)) {
        stopifnot(inf_num(x) != "0", as.numeric(inf_num(x)) > 0)
      }
    },
    "Report distinguishes marginal and simultaneous intervals" = function() {
      s <- paste(readLines(file.path(root, "reports/inference_report.md")), collapse = "\n")
      stopifnot(
        grepl("95% marginal CI", s, fixed = TRUE),
        grepl("95% simultaneous CI", s, fixed = TRUE),
        grepl("p (Tukey-adjusted)", s, fixed = TRUE),
        grepl("p (Holm-adjusted within 3 contrasts)", s, fixed = TRUE)
      )
    },
    "F04 caveat is prominent in the report with actual diagnostics" = function() {
      s <- readLines(file.path(root, "reports/inference_report.md"))
      idx <- grep("^### Prominent F04", s)
      stopifnot(
        length(idx) == 1,
        idx < 30,
        grepl("cell size of 5", s[idx + 1], fixed = TRUE),
        grepl("2.06384", s[idx + 1], fixed = TRUE)
      )
    },
    "Continuous S02 caveat distinguishes additive and interaction HC3 sources" = function() {
      s <- inf_f04_warning(a)
      for (t in c(
          "additive-model main-effect", "full bilinear interaction", "HC3 Wald",
          "full-model coefficients", "same synthetic cohort", "not independent replications"
        )) {
        stopifnot(grepl(t, s, fixed = TRUE))
      }
    }
  )
}
