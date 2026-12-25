# Phase 3 explanatory inference only. No predictive splitting or training.
inf_seed <- function(seed, fun) {
  exists_seed <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
  if (exists_seed) old <- get(".Random.seed", .GlobalEnv)
  on.exit(
    if (exists_seed) {
      assign(".Random.seed", old, .GlobalEnv)
    } else if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  )
  set.seed(seed)
  fun()
}

inf_ncp_ci <- function(stat, df1, df2 = NULL) {
  if (!is.finite(stat) || stat < 0) return(c(NA_real_, NA_real_))
  cdf <- function(lambda) {
    if (is.null(df2)) {
      stats::pchisq(stat, df1, ncp = lambda)
    } else {
      stats::pf(stat, df1, df2, ncp = lambda)
    }
  }
  # For chi-square, an upper endpoint requires CDF(stat; lambda)=.025.
  # The CDF is decreasing on lambda>=0. A value <=.025 at zero cannot
  # be repaired by substituting lambda=0 for a nonexistent positive root.
  if (is.null(df2) && cdf(0) <= .025) {
    return(
      structure(
        c(NA_real_, NA_real_),
        reason = sprintf(
          "No positive noncentral chi-square upper-endpoint root: CDF(stat; df, ncp=0)=%.17g <= 0.025 and decreases for ncp>=0",
          cdf(0)
        )
      )
    )
  }
  solve <- function(target) {
    if (cdf(0) <= target) return(0)
    upper <- max(1, stat * df1 * 2)
    while (cdf(upper) > target && upper < 1e8) upper <- upper * 2
    stats::uniroot(function(z) cdf(z) - target, c(0, upper), tol = 1e-8)$root
  }
  c(solve(.975), solve(.025))
}

inf_cramer_ci <- function(stat, df, denominator) {
  stopifnot(
    is.finite(stat), stat >= 0, is.finite(df), df > 0, is.finite(denominator), denominator > 0
  )
  estimate <- sqrt(stat / denominator)
  lambda <- inf_ncp_ci(stat, df)
  ci <- pmin(sqrt(lambda / denominator), 1)
  reason <- attr(lambda, "reason")
  if (anyNA(ci)) {
    if (is.null(reason)) reason <- "Noncentral chi-square inversion did not yield finite endpoints"
  } else if (ci[1] > estimate || ci[2] < estimate) {
    reason <- "Noncentral chi-square reference interval does not contain the uncorrected plug-in V estimate; no endpoint padding or zero substitution applied"
    ci <- c(NA_real_, NA_real_)
  } else {
    reason <- ""
  }
  list(
    estimate = estimate,
    ci = ci,
    status = if (anyNA(ci)) "unavailable" else "available",
    reason = reason
  )
}

inf_eta <- function(F, df1, df2) {
  lambda <- inf_ncp_ci(F, df1, df2)
  c(
    estimate = F * df1 / (F * df1 + df2),
    low = lambda[1] / (lambda[1] + df2),
    high = lambda[2] / (lambda[2] + df2)
  )
}

inf_wilson <- function(x, n, level = .95) {
  stopifnot(n > 0, x >= 0, x <= n)
  z <- stats::qnorm(1 - (1 - level) / 2)
  p <- x / n
  den <- 1 + z * z / n
  c(
    low = (p + z * z / (2 * n) - z * sqrt(p * (1 - p) / n + z * z / (4 * n * n))) / den,
    high = (p + z * z / (2 * n) + z * sqrt(p * (1 - p) / n + z * z / (4 * n * n))) / den
  )
}

inf_risk_difference <- function(x, n) {
  stopifnot(length(x) == 2, length(n) == 2)
  p <- x / n
  ci1 <- inf_wilson(x[1], n[1])
  ci2 <- inf_wilson(x[2], n[2])
  delta <- p[1] - p[2]
  c(
    estimate = delta,
    low = delta - sqrt((p[1] - ci1[1])^2 + (ci2[2] - p[2])^2),
    high = delta + sqrt((ci1[2] - p[1])^2 + (p[2] - ci2[1])^2)
  )
}

inf_hc3 <- function(fit, indices) {
  X <- stats::model.matrix(fit)
  e <- stats::residuals(fit)
  h <- stats::hatvalues(fit)
  if (fit$rank < ncol(X) || any(h >= 1 - 1e-10)) {
    stop("HC3 requires full rank and leverage below one")
  }
  bread <- chol2inv(chol(crossprod(X)))
  meat <- crossprod(X * (e / (1 - h)))
  V <- bread %*% meat %*% bread
  b <- stats::coef(fit)
  q <- length(indices)
  v <- V[indices, indices, drop = FALSE]
  z <- b[indices]
  F <- as.numeric(crossprod(z, solve(v, z)) / q)
  list(
    F = F,
    df1 = q,
    df2 = fit$df.residual,
    p = stats::pf(F, q, fit$df.residual, lower.tail = FALSE),
    vcov = V
  )
}

inf_iqr_keep <- function(x) {
  if (!is.numeric(x)) return(rep(TRUE, length(x)))
  if (all(is.na(x))) return(rep(TRUE, length(x)))
  # Binary numerical codes represent categories, not continuous outlier scales.
  if (length(unique(x[!is.na(x)])) <= 2L) return(rep(TRUE, length(x)))
  q <- stats::quantile(x, c(.25, .75), na.rm = TRUE, type = 7)
  span <- q[2] - q[1]
  is.na(x) | (x >= q[1] - 1.5 * span & x <= q[2] + 1.5 * span)
}

inf_bin <- function(x) {
  r <- range(x, na.rm = TRUE)
  dx <- diff(r)
  if (dx == 0) stop("Cannot form legacy bins from constant input")
  breaks <- seq(r[1], r[2], length.out = 4)
  breaks[c(1, 4)] <- breaks[c(1, 4)] + c(-1, 1) * dx * .001
  list(value = cut(x, breaks, include.lowest = TRUE), breaks = breaks)
}

inf_prepare <- function(spec, full, undergraduate, scenario) {
  d <- if (spec$cohort == "full") full else undergraduate
  total <- nrow(d)
  vars <- unique(c(spec$outcome, spec$group_a, spec$group_b))
  vars <- vars[nzchar(vars)]
  missing_fields <- c(
    "attendance_percentage", "time_management_score", "notes_quality", "previous_gpa",
    "sleep_quality", "parent_education"
  )
  scenario_removed <- 0L
  if (scenario == "six_field_complete") {
    ok <- stats::complete.cases(d[, missing_fields])
    scenario_removed <- sum(!ok)
    d <- d[ok, , drop = FALSE]
  }
  if (scenario == "retrospective_single_imputation") {
    for (v in missing_fields) {
      if (is.numeric(d[[v]])) {
        d[[v]][is.na(d[[v]])] <- stats::median(d[[v]], na.rm = TRUE)
      } else {
        d[[v]] <- as.character(d[[v]])
        d[[v]][is.na(d[[v]])] <- "[MISSING]"
      }
    }
  }
  if (scenario == "iqr_exclusion_sensitivity") {
    ok <- Reduce(`&`, lapply(d[, vars, drop = FALSE], inf_iqr_keep))
    scenario_removed <- sum(!ok)
    d <- d[ok, , drop = FALSE]
  }
  restriction_removed <- 0L
  if (nzchar(spec$levels)) {
    allowed <- strsplit(spec$levels, "|", fixed = TRUE)[[1]]
    keep <- is.na(d[[spec$group_a]]) | as.character(d[[spec$group_a]]) %in% allowed
    restriction_removed <- sum(!keep)
    d <- d[keep, , drop = FALSE]
  }
  ok <- stats::complete.cases(d[, vars, drop = FALSE])
  missing_removed <- sum(!ok)
  d <- d[ok, , drop = FALSE]
  z <- data.frame(y = d[[spec$outcome]], a = d[[spec$group_a]])
  if (nzchar(spec$group_b)) z$b <- d[[spec$group_b]]
  bins <- data.frame(variable = character(), break_index = integer(), boundary = double())
  if (spec$kind == "binned_factorial") {
    for (v in c("a", "b")) {
      if (is.numeric(z[[v]])) {
        b <- inf_bin(z[[v]])
        bins <- rbind(
          bins,
          data.frame(
            variable = if (v == "a") spec$group_a else spec$group_b,
            break_index = seq_along(b$breaks),
            boundary = b$breaks
          )
        )
        z[[v]] <- b$value
      }
    }
  }
  if (spec$kind != "continuous") {
    z$a <- if (nzchar(spec$levels)) {
      factor(z$a, levels = strsplit(spec$levels, "|", fixed = TRUE)[[1]])
    } else {
      factor(z$a)
    }
  }
  if (spec$kind %in% c("factorial", "binned_factorial")) z$b <- factor(z$b)
  if (spec$kind == "continuous") {
    if (is.numeric(z$a)) z$a <- z$a - mean(z$a) else z$a <- factor(z$a)
    z$b <- z$b - mean(z$b)
  }
  list(
    data = z,
    bins = bins,
    account = data.frame(
      n_total = total,
      n_used = nrow(z),
      scenario_removed = scenario_removed,
      restriction_removed = restriction_removed,
      missing_removed = missing_removed
    )
  )
}

inf_analyse <- function(spec, prepared, scenario) {
  d <- prepared$data
  kind <- spec$kind
  rows <- list()
  diagnostics <- list()
  details <- list()
  groups <- list()
  legacy <- data.frame()
  coefficients <- data.frame()
  emit <- function(
    term,
    method,
    stat,
    df1,
    df2,
    p,
    effect,
    ci,
    label,
    ci_method,
    scope = "primary"
  ) {
    rows[[length(rows) + 1L]] <<- data.frame(
      id = spec$id,
      scenario = scenario,
      term = term,
      method = method,
      statistic = as.numeric(stat),
      df1 = as.numeric(df1),
      df2 = as.numeric(df2),
      p_value = as.numeric(p),
      effect = as.numeric(effect),
      conf_low = as.numeric(ci[1]),
      conf_high = as.numeric(ci[2]),
      effect_label = label,
      ci_method = ci_method,
      family = spec$family,
      scope = scope,
      synthetic = TRUE,
      ci_status = if (all(is.finite(ci))) "available" else "unavailable",
      ci_reason = if (all(is.finite(ci))) "" else ci_method,
      stringsAsFactors = FALSE
    )
  }
  diag <- function(check, value, note) {
    diagnostics[[length(diagnostics) + 1L]] <<- data.frame(
      check = check,
      value = as.character(value),
      note = note
    )
  }
  groupvars <- if ("b" %in% names(d) && is.factor(d$b)) {
    interaction(d$a, d$b, drop = FALSE)
  } else if (is.factor(d$a)) {
    d$a
  } else {
    factor(rep("All", nrow(d)))
  }
  for (g in levels(groupvars)) {
    v <- d$y[groupvars == g]
    num <- is.numeric(v)
    groups[[length(groups) + 1L]] <- data.frame(
      group = g,
      n = length(v),
      mean = if (num && length(v)) mean(v) else NA_real_,
      sd = if (num) stats::sd(v) else NA_real_,
      fail = if (!num) sum(v == "Fail") else NA_integer_
    )
  }
  if (kind == "welch") {
    x <- d$y[d$a == levels(d$a)[1]]
    y <- d$y[d$a == levels(d$a)[2]]
    tt <- stats::t.test(x, y, var.equal = FALSE)
    emit(
      "first minus second", "Welch two-sample t", tt$statistic, tt$parameter, NA, tt$p.value,
      mean(x) - mean(y), tt$conf.int, "Mean difference (outcome units)", "Welch t 95% marginal"
    )
    pooled <- sqrt(
      ((length(x) - 1) * stats::var(x) + (length(y) - 1) * stats::var(y)) /
        (length(x) + length(y) - 2)
    )
    diag(
      "Hedges_g_auxiliary",
      (1 - 3 / (4 * (length(x) + length(y)) - 9)) * (mean(x) - mean(y)) / pooled,
      "Auxiliary standardized effect; primary uncertainty is raw-unit Welch CI"
    )
    diag(
      "variance_ratio",
      max(stats::var(x), stats::var(y)) / min(stats::var(x), stats::var(y)),
      "Welch does not require equal variances; large n supports approximation, not independence"
    )
    for (g in levels(d$a)) {
      v <- d$y[d$a == g]
      m <- eda_numeric(v)
      diag(
        paste0("shape_", g),
        paste(signif(m[c("skewness_g1", "kurtosis_excess_g2")], 5), collapse = ";"),
        "Skewness; excess kurtosis; bounded/clipped or count outcomes need caution"
      )
    }
  } else if (kind %in% c("chi", "proportion")) {
    if (kind == "proportion") d$y <- factor(d$y, levels = c("Fail", "Pass"))
    tab <- table(d$a, d$y)
    tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
    if (nrow(tab) < 2L || ncol(tab) < 2L) {
      stop(
        "Association inference needs at least two observed groups and outcome categories; no goodness-of-fit substitution"
      )
    }
    unc <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
    sparse <- min(unc$expected) < 1 || mean(unc$expected < 5) > .2
    test <- if (kind == "proportion") {
      suppressWarnings(stats::prop.test(tab[, "Fail"], rowSums(tab), correct = FALSE))
    } else {
      suppressWarnings(stats::chisq.test(tab, correct = TRUE))
    }
    if (sparse) {
      test <- inf_seed(303, function() stats::chisq.test(tab, simulate.p.value = TRUE, B = 9999))
    }
    denom <- sum(tab) * min(nrow(tab) - 1, ncol(tab) - 1)
    vci <- inf_cramer_ci(as.numeric(unc$statistic), as.numeric(unc$parameter), denom)
    v <- vci$estimate
    ci <- vci$ci
    if (kind == "proportion" && nrow(tab) == 2) {
      rd <- inf_risk_difference(tab[, "Fail"], rowSums(tab))
      emit(
        "first minus second Fail", "Uncorrected proportion chi-square", test$statistic,
        if (sparse) NA else test$parameter, NA, test$p.value, rd[1], rd[-1],
        "Failure risk difference (probability)", "Newcombe hybrid Wilson 95% marginal"
      )
    } else {
      emit(
        "omnibus association",
        if (sparse) "Fixed-margin Monte Carlo chi-square B=9999" else test$method,
        test$statistic,
        if (sparse) NA else test$parameter,
        NA,
        test$p.value,
        v,
        ci,
        "Cramer V (uncorrected)",
        if (vci$status == "available") {
          "Noncentral chi-square 95% marginal, approximate; lower boundary may be zero"
        } else {
          paste("95% marginal CI unavailable:", vci$reason)
        }
      )
    }
    diag(
      "minimum_expected",
      min(unc$expected),
      "Expected-cell adequacy: none below 1 and at most 20% below 5"
    )
    diag(
      "fraction_expected_below_5",
      mean(unc$expected < 5),
      "Monte Carlo used if inadequacy criterion holds; seed 303"
    )
    details[[1]] <- data.frame(
      group = rep(rownames(tab), ncol(tab)),
      category = rep(colnames(tab), each = nrow(tab)),
      observed = as.vector(tab),
      expected = as.vector(unc$expected),
      standardized_residual = as.vector(unc$stdres)
    )
    if (kind == "proportion") {
      for (g in rownames(tab)) {
        ci <- inf_wilson(tab[g, "Fail"], sum(tab[g, ]))
        diag(
          paste0("Fail_rate_", g),
          tab[g, "Fail"] / sum(tab[g, ]),
          sprintf("Wilson 95%% CI [%.8f, %.8f]; n=%d", ci[1], ci[2], sum(tab[g, ]))
        )
      }
    }
  } else {
    if (kind == "levene") d$y <- abs(d$y - ave(d$y, d$a, FUN = stats::median))
    single <- kind %in% c("levene", "oneway")
    fit <- if (single) stats::lm(y ~ a, data = d) else stats::lm(y ~ a * b, data = d)
    additive <- if (single) NULL else stats::lm(y ~ a + b, data = d)
    tests <- if (single) {
      list(a = list(reduced = stats::lm(y ~ 1, data = d), full = fit, term = 1L))
    } else {
      list(
        a = list(reduced = stats::lm(y ~ b, data = d), full = additive, term = 1L),
        b = list(reduced = stats::lm(y ~ a, data = d), full = additive, term = 2L),
        `a:b` = list(reduced = additive, full = fit, term = 3L)
      )
    }
    for (term in names(tests)) {
      pair <- tests[[term]]
      an <- stats::anova(pair$reduced, pair$full)
      F <- an$F[2]
      df1 <- an$Df[2]
      df2 <- pair$full$df.residual
      eff <- inf_eta(F, df1, df2)
      emit(
        term,
        if (kind == "levene") {
          "Brown-Forsythe median-centred Levene equivalent"
        } else {
          "Nested-model partial F"
        },
        F,
        df1,
        df2,
        an$`Pr(>F)`[2],
        eff[1],
        eff[-1],
        "Partial eta squared",
        "Noncentral F 95%, approximate lambda/(lambda+df_error)"
      )
      if (!single) {
        X <- stats::model.matrix(pair$full)
        indices <- which(attr(X, "assign") == pair$term)
        rob <- inf_hc3(pair$full, indices)
        emit(
          term,
          "HC3 robust Wald F sensitivity",
          rob$F,
          rob$df1,
          rob$df2,
          rob$p,
          eff[1],
          c(NA, NA),
          "Partial eta squared (classical descriptive)",
          "Robust omnibus effect CI unavailable; see HC3 coefficient intervals",
          "robust_sensitivity"
        )
      }
    }
    if (kind == "oneway") {
      wel <- stats::oneway.test(y ~ a, data = d, var.equal = FALSE)
      emit(
        "a",
        "Welch one-way sensitivity",
        wel$statistic,
        wel$parameter[1],
        wel$parameter[2],
        wel$p.value,
        NA,
        c(NA, NA),
        "Omnibus mean equality test",
        "Welch omnibus has no scalar effect CI; see pairwise mean differences",
        "robust_sensitivity"
      )
    }
    seqtab <- stats::anova(fit)
    legacy <- data.frame(
      term = rownames(seqtab),
      df = seqtab$Df,
      sum_sq = seqtab$`Sum Sq`,
      F = seqtab$`F value`,
      p_value = seqtab$`Pr(>F)`
    )
    e <- stats::residuals(fit)
    sm <- eda_numeric(e)
    sh <- inf_seed(
      303,
      function() stats::shapiro.test(if (length(e) > 5000) sample(e, 5000) else e)
    )
    diag(
      "residual_skewness",
      sm["skewness_g1"],
      "Bounded/clipped synthetic values; shape diagnostics do not establish independence"
    )
    diag(
      "residual_excess_kurtosis",
      sm["kurtosis_excess_g2"],
      "Assess with residual quantiles; large-n tests detect tiny deviations"
    )
    diag(
      "Shapiro_p",
      sh$p.value,
      paste(
        "Deterministic maximum 5000 residual subsample; not proof of normality; n=",
        min(5000, length(e))
      )
    )
    for (p in c(.01, .05, .5, .95, .99)) {
      diag(
        paste0("residual_quantile_", p),
        stats::quantile(e, p),
        "Residual in outcome units (absolute deviation units for Levene)"
      )
    }
    diag("max_leverage", max(stats::hatvalues(fit)), "Report leverage; retain records")
    diag(
      "max_Cooks_distance",
      max(stats::cooks.distance(fit)),
      "Report influence; no automatic deletion"
    )
    diag("min_cell_n", min(table(groupvars)), "Small/empty factorial cells constrain inference")
    variances <- tapply(e, groupvars, stats::var)
    variances <- variances[is.finite(variances) & variances > 0]
    if (length(variances) > 1) {
      diag(
        "residual_group_variance_ratio",
        max(variances) / min(variances),
        "Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests"
      )
    }
    band <- inf_fitted_bands(stats::fitted(fit))
    if (kind == "continuous" && nlevels(band) > 1) {
      means <- tapply(e, band, mean)
      spreads <- tapply(e, band, stats::sd)
      diag(
        "max_abs_fitted_bin_residual_mean",
        max(abs(means), na.rm = TRUE),
        "Fitted-decile residual means assess departures from mean specification; no normality or linearity guarantee"
      )
      diag(
        "fitted_bin_residual_sd_ratio",
        max(spreads, na.rm = TRUE) / min(spreads[spreads > 0], na.rm = TRUE),
        "Fitted-decile spread ratio assesses nonconstant residual variation"
      )
    }
    if (kind == "continuous") {
      rob <- inf_hc3(fit, seq_along(stats::coef(fit))[-1])
      b <- stats::coef(fit)
      se <- sqrt(base::diag(rob$vcov))
      critical <- stats::qt(.975, fit$df.residual)
      coefficients <- data.frame(
        term = names(b),
        estimate = b,
        std_error_HC3 = se,
        conf_low = b - critical * se,
        conf_high = b + critical * se,
        p_value = 2 * stats::pt(-abs(b / se), fit$df.residual),
        interpretation = "Conditional cross-sectional coefficient at centred numeric means; synthetic association only"
      )
    }
  }
  bind <- function(x) if (length(x)) do.call(rbind, x) else data.frame()
  list(
    results = bind(rows),
    diagnostics = bind(diagnostics),
    cells = bind(details),
    groups = bind(groups),
    legacy = legacy,
    coefficients = coefficients
  )
}

inf_posthoc <- function(d) {
  fit <- stats::aov(y ~ a, data = d)
  tu <- stats::TukeyHSD(fit)$a
  tukey <- data.frame(
    comparison = rownames(tu),
    method = "Tukey-Kramer difficulty",
    estimate = tu[, 1],
    conf_low = tu[, 2],
    conf_high = tu[, 3],
    p_adjusted = tu[, 4],
    interval = "95% familywise under homoscedastic model"
  )
  combinations <- utils::combn(levels(d$a), 2, simplify = FALSE)
  m <- length(combinations)
  welch <- do.call(rbind, lapply(combinations, function(g) {
    tt <- stats::t.test(d$y[d$a == g[2]], d$y[d$a == g[1]], conf.level = 1 - .05 / m)
    data.frame(
      comparison = paste(g[2], g[1], sep = "-"),
      method = "Pairwise Welch difficulty",
      estimate = unname(diff(rev(tt$estimate))),
      conf_low = tt$conf.int[1],
      conf_high = tt$conf.int[2],
      p_adjusted = tt$p.value,
      interval = "Bonferroni simultaneous >=95% within 3 difficulty contrasts"
    )
  }))
  welch$p_adjusted <- stats::p.adjust(welch$p_adjusted, "holm")
  rbind(tukey, welch)
}

run_inference_analysis <- function(registry, full, undergraduate) {
  all <- list()
  meta <- list()
  scenarios <- c(
    "available_case", "six_field_complete", "retrospective_single_imputation",
    "iqr_exclusion_sensitivity"
  )
  for (scenario in scenarios) {
    for (i in seq_len(nrow(registry))) {
      spec <- registry[i, ]
      p <- inf_prepare(spec, full, undergraduate, scenario)
      a <- inf_analyse(spec, p, scenario)
      for (key in c("results", "diagnostics", "cells", "groups", "legacy", "coefficients")) {
        if (nrow(a[[key]])) {
          z <- a[[key]]
          if (key != "results") z <- cbind(id = spec$id, scenario = scenario, z)
          all[[key]] <- c(all[[key]], list(z))
        }
      }
      if (nrow(p$bins)) {
        all$bins <- c(all$bins, list(cbind(id = spec$id, scenario = scenario, p$bins)))
      }
      meta[[length(meta) + 1L]] <- cbind(id = spec$id, scenario = scenario, p$account)
      if (spec$id == "A01" && scenario == "available_case") all$posthoc <- list(inf_posthoc(p$data))
    }
  }
  out <- lapply(all, function(x) do.call(rbind, x))
  out$accounting <- do.call(rbind, meta)
  z <- out$results
  z$p_holm_family <- NA_real_
  z$p_holm_global <- NA_real_
  for (scenario in unique(z$scenario)) {
    for (scope in unique(z$scope)) {
      idx <- which(z$scenario == scenario & z$scope == scope)
      z$p_holm_global[idx] <- stats::p.adjust(z$p_value[idx], "holm")
      for (f in unique(z$family[idx])) {
        ii <- idx[z$family[idx] == f]
        z$p_holm_family[ii] <- stats::p.adjust(z$p_value[ii], "holm")
      }
    }
  }
  out$results <- z
  if (nrow(out$coefficients)) {
    out$coefficients$p_holm <- NA_real_
    for (s in unique(out$coefficients$scenario)) {
      idx <- which(out$coefficients$scenario == s & out$coefficients$term != "(Intercept)")
      out$coefficients$p_holm[idx] <- stats::p.adjust(out$coefficients$p_value[idx], "holm")
    }
  }
  out
}

# Ten bands with about the same number of records. Equal estimates can differ in their last digit,
# and that must not split them into two bands. So limits that are nearly equal count as one, and a
# value that is nearly equal to a limit belongs to the band below it.
inf_fitted_bands <- function(fitted, nearly = 1e-8) {
  limits <- unname(stats::quantile(fitted, seq(0, 1, length.out = 11)))
  limits <- limits[c(TRUE, diff(limits) > nearly)]
  if (length(limits) < 2L) return(factor(rep("all", length(fitted))))
  limits <- limits + c(-nearly, rep(nearly, length(limits) - 1L))
  cut(fitted, limits, include.lowest = TRUE)
}
