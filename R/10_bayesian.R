# Bayesian logistic regression and a matched classical comparison. Rules are frozen in
# docs/PHASE8_ANALYSIS_PROTOCOL.md. The event is Fail: every coefficient is a log-odds of failing.
BAYES_PRIORS <- c("weak", "tight", "wide")

# Read the frozen settings; stop if a protocol file has changed.
bayes_config <- function(root) {
  freeze <- utils::read.csv(
    file.path(root, "outputs/bayesian/protocol_freeze.csv"),
    stringsAsFactors = FALSE
  )
  if (!identical(unname(tools::md5sum(file.path(root, freeze$path))), freeze$md5)) {
    stop("Phase 8 protocol or settings changed after it was frozen", call. = FALSE)
  }
  s <- utils::read.csv(
    file.path(root, "config/phase8_bayesian_settings.csv"),
    stringsAsFactors = FALSE,
    colClasses = "character"
  )
  value <- stats::setNames(strsplit(s$value, "|", fixed = TRUE), s$key)
  numeric_keys <- setdiff(s$key, c("version", "core_predictors"))
  contract <- predictive_contract()
  list(
    settings = lapply(value[numeric_keys], as.numeric),
    predictors = list(
      core_4 = value$core_predictors,
      full_36 = contract$variable[contract$retrospective_eligible]
    ),
    frozen = freeze$md5
  )
}

# ---- Data and design --------------------------------------------------------------------------

# Class-stratified sample with the training Fail share. Returns sorted row numbers.
bayes_sample_rows <- function(outcome, n, seed) {
  fail <- which(outcome == "Fail")
  pass <- which(outcome == "Pass")
  n_fail <- round(n * length(fail) / length(outcome))
  p4_seed(seed, function() {
    sort(c(fail[sample.int(length(fail), n_fail)], pass[sample.int(length(pass), n - n_fail)]))
  })
}

bayes_recipe <- function(sample, predictors) {
  p4_fit_recipe(
    sample[, predictors, drop = FALSE],
    predictors,
    sample$student_id,
    normalize = FALSE
  )
}

bayes_matrix <- function(recipe, data) {
  X <- as.matrix(p4_bake(recipe, data[, recipe$predictors, drop = FALSE]))
  rownames(X) <- NULL
  X
}

# ---- Classical comparator ---------------------------------------------------------------------
bayes_fit_glm <- function(X, y, separation_limit = 10) {
  seconds <- system.time(
    fit <- suppressWarnings(
      stats::glm.fit(
        cbind(`(Intercept)` = 1, X),
        y,
        family = stats::binomial(),
        control = stats::glm.control(maxit = 100)
      )
    )
  )[["elapsed"]]
  R <- qr.R(fit$qr)
  order <- fit$qr$pivot[seq_len(fit$rank)]
  se <- stats::setNames(rep(NA_real_, length(fit$coefficients)), names(fit$coefficients))
  se[order] <- sqrt(diag(chol2inv(R[seq_len(fit$rank), seq_len(fit$rank), drop = FALSE])))
  # Small samples can leave a column inestimable; it then contributes nothing, as in predict.glm.
  size <- abs(fit$coefficients[-1] * apply(X, 2, stats::sd))
  list(
    coefficients = fit$coefficients,
    se = se,
    converged = fit$converged,
    separated = any(size > separation_limit, na.rm = TRUE),
    seconds = seconds
  )
}

bayes_match_columns <- function(X, terms) {
  if (!identical(c("(Intercept)", colnames(X)), terms)) {
    stop("Design columns do not match the fitted coefficients", call. = FALSE)
  }
}

bayes_glm_predict <- function(fit, X) {
  bayes_match_columns(X, names(fit$coefficients))
  b <- ifelse(is.na(fit$coefficients), 0, fit$coefficients)
  as.numeric(stats::plogis(cbind(1, X) %*% b))
}

# ---- Stan fit and convergence -----------------------------------------------------------------
bayes_parameter_diagnostics <- function(draws) {
  each <- function(f) unname(apply(draws, 3, f))
  data.frame(
    term = dimnames(draws)[[3]],
    rhat = each(posterior::rhat),
    ess_bulk = each(posterior::ess_bulk),
    ess_tail = each(posterior::ess_tail)
  )
}

bayes_chain_diagnostics <- function(stanfit, max_treedepth) {
  do.call(
    rbind,
    lapply(seq_along(p <- rstan::get_sampler_params(stanfit, inc_warmup = FALSE)), function(k) {
      energy <- p[[k]][, "energy__"]
      data.frame(
        chain = k,
        divergent = sum(p[[k]][, "divergent__"]),
        treedepth_hits = sum(p[[k]][, "treedepth__"] >= max_treedepth),
        ebfmi = mean(diff(energy)^2) / stats::var(energy),
        mean_acceptance = mean(p[[k]][, "accept_stat__"])
      )
    })
  )
}

bayes_gate <- function(parameters, chains, s) {
  checks <- c(
    rhat = all(is.finite(parameters$rhat)) && max(parameters$rhat) <= s$max_rhat,
    ess = min(parameters$ess_bulk, parameters$ess_tail) >= s$min_ess,
    divergences = sum(chains$divergent) == 0,
    treedepth = sum(chains$treedepth_hits) == 0,
    ebfmi = min(chains$ebfmi) >= s$min_ebfmi
  )
  list(passed = all(checks), checks = checks)
}

# One planned refit with twice the iterations if the gate fails; never a third attempt.
bayes_fit_checked <- function(fit_function, iterations) {
  fit <- fit_function(iterations)
  fit$attempts <- 1
  if (!fit$gate$passed) {
    fit <- fit_function(2 * iterations)
    fit$attempts <- 2
  }
  fit
}

bayes_fit_stan <- function(
  X,
  y,
  prior_scale,
  s,
  cores,
  iterations = s$iterations,
  seed = s$mcmc_seed
) {
  max_treedepth <- 15
  messages <- character()
  d <- data.frame(.outcome = y, X, check.names = FALSE)
  seconds <- system.time(
    fit <- withCallingHandlers(
      rstanarm::stan_glm(
        .outcome ~ .,
        data = d,
        family = stats::binomial(),
        prior = rstanarm::normal(0, prior_scale, autoscale = TRUE),
        prior_intercept = rstanarm::normal(0, s$prior_scale_intercept, autoscale = TRUE),
        chains = s$chains,
        iter = iterations,
        cores = cores,
        seed = seed,
        refresh = 0,
        control = list(adapt_delta = s$adapt_delta, max_treedepth = max_treedepth)
      ),
      warning = function(w) {
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  )[["elapsed"]]
  draws <- as.array(fit)
  draws <- array(
    draws,
    dim(draws),
    list(NULL, NULL, gsub("`", "", dimnames(draws)[[3]], fixed = TRUE))
  )
  bayes_match_columns(X, dimnames(draws)[[3]])
  prior <- rstanarm::prior_summary(fit)
  scale_of <- function(p) as.numeric(if (is.null(p$adjusted_scale)) p$scale else p$adjusted_scale)
  parameters <- bayes_parameter_diagnostics(draws)
  chains <- bayes_chain_diagnostics(fit$stanfit, max_treedepth)
  time <- rstan::get_elapsed_time(fit$stanfit)
  list(
    draws = draws,
    parameters = parameters,
    chains = chains,
    gate = bayes_gate(parameters, chains, s),
    prior = list(
      coefficient_scale = stats::setNames(rep_len(scale_of(prior$prior), ncol(X)), colnames(X)),
      intercept_scale = scale_of(prior$prior_intercept)
    ),
    iterations = iterations,
    seconds = seconds,
    longest_chain_seconds = max(rowSums(time)),
    total_chain_seconds = sum(time),
    warnings = unique(messages)
  )
}

# Saved fits carry a fingerprint of their data and settings, so a stale fit can never be reused.
bayes_fingerprint <- function(...) {
  f <- tempfile()
  on.exit(unlink(f))
  saveRDS(list(...), f, compress = FALSE)
  unname(tools::md5sum(f))
}

bayes_check_saved <- function(fit, fingerprint, label) {
  if (!identical(fit$fingerprint, fingerprint)) {
    stop(
      "Saved Bayesian fit '",
      label,
      "' does not match the current data or settings; run --mode=full",
      call. = FALSE
    )
  }
  fit
}

# ---- Prediction and checks --------------------------------------------------------------------
bayes_flatten <- function(draws) {
  matrix(draws, ncol = dim(draws)[3], dimnames = list(NULL, dimnames(draws)[[3]]))
}

# Posterior mean and central interval of P(Fail) for each row, in chunks to limit memory.
bayes_predict <- function(draws, X, level, chunk = 1000L) {
  bayes_match_columns(X, dimnames(draws)[[3]])
  b <- bayes_flatten(draws)
  tail <- (1 - level) / 2
  parts <- lapply(split(seq_len(nrow(X)), ceiling(seq_len(nrow(X)) / chunk)), function(i) {
    p <- stats::plogis(tcrossprod(b, cbind(1, X[i, , drop = FALSE])))
    q <- apply(p, 2, stats::quantile, probs = c(tail, 1 - tail), names = FALSE)
    data.frame(mean = colMeans(p), low = q[1, ], high = q[2, ])
  })
  z <- do.call(rbind, parts)
  rownames(z) <- NULL
  z
}

# What the prior implies for P(Fail) before any outcome is seen. The intercept prior refers to
# centred predictors.
bayes_prior_predictive <- function(X, coefficient_scale, intercept_scale, draws, seed) {
  p <- p4_seed(seed, function() {
    b <- matrix(stats::rnorm(draws * ncol(X), 0, rep(coefficient_scale, each = draws)), draws)
    stats::plogis(stats::rnorm(draws, 0, intercept_scale) + tcrossprod(b, scale(X, scale = FALSE)))
  })
  share <- unname(stats::quantile(rowMeans(p), c(.025, .5, .975)))
  data.frame(
    fail_share_low = share[1],
    fail_share_median = share[2],
    fail_share_high = share[3],
    extreme_share = mean(p < .01 | p > .99)
  )
}

# Replicated outcome sets compared with the observed Fail rate, overall and by group.
bayes_posterior_predictive <- function(draws, X, y, groups, n_draws, seed, level) {
  b <- bayes_flatten(draws)
  replicated <- p4_seed(seed, function() {
    p <- stats::plogis(
      tcrossprod(cbind(1, X), b[sample.int(nrow(b), min(n_draws, nrow(b))), , drop = FALSE])
    )
    matrix(as.numeric(stats::runif(length(p)) < p), nrow(p))
  })
  groups <- c(list(overall = rep("all", length(y))), groups)
  tail <- (1 - level) / 2
  do.call(rbind, lapply(names(groups), function(v) {
    g <- factor(groups[[v]])
    size <- as.vector(table(g))
    rates <- rowsum(replicated, g) / size
    q <- apply(rates, 1, stats::quantile, probs = c(tail, 1 - tail), names = FALSE)
    observed <- as.vector(tapply(y, g, mean))
    data.frame(
      variable = v,
      level = levels(g),
      n = size,
      observed = observed,
      replicated_mean = rowMeans(rates),
      low = q[1, ],
      high = q[2, ],
      inside = observed >= q[1, ] - 1e-12 & observed <= q[2, ] + 1e-12,
      row.names = NULL
    )
  }))
}

bayes_scores <- function(y, p) {
  m <- p4_classification_metrics(y, p)[
    c("log_loss", "brier", "roc_auc", "pr_auc_average_precision")
  ]
  k <- p4_calibration(y, p)
  data.frame(as.list(m), calibration_intercept = k[["citl"]], calibration_slope = k[["slope"]])
}

bayes_flip <- function(x) -x[c(1, 3, 2)] # Estimate and interval for Fail, restated for Pass.

# ---- Comparison tables ------------------------------------------------------------------------
bayes_pick <- function(z, set, model, evaluation) {
  z[z$predictors == set & z$model == model & z$evaluation == evaluation, ]
}

bayes_metric_table <- function(predictions) {
  key <- unique(predictions[c("predictors", "model", "evaluation")])
  do.call(rbind, lapply(seq_len(nrow(key)), function(i) {
    v <- bayes_pick(predictions, key$predictors[i], key$model[i], key$evaluation[i])
    data.frame(key[i, ], n = nrow(v), bayes_scores(v$actual, v$probability), row.names = NULL)
  }))
}

bayes_comparison_table <- function(predictions, metrics, s) {
  rows <- list()
  evaluations <- c("validation", "unused_training")
  for (set in unique(metrics$predictors)) {
    for (model in paste0("bayes_", BAYES_PRIORS)) {
      change <- vapply(
        evaluations,
        function(e) {
          bayes_pick(metrics, set, model, e)$log_loss /
            bayes_pick(metrics, set, "glm_matched", e)$log_loss - 1
        },
        numeric(1)
      )
      a <- bayes_pick(predictions, set, model, "validation")
      b <- bayes_pick(predictions, set, "glm_matched", "validation")
      stopifnot(identical(a$student_id, b$student_id))
      interval <- pca_bootstrap_difference(
        a$actual, a$probability, b$probability, "classification", s$bootstrap_B, s$bootstrap_seed
      )
      gap <- abs(a$probability - b$probability)
      rows[[length(rows) + 1L]] <- data.frame(
        predictors = set,
        model = model,
        validation_change = change[[1]],
        unused_training_change = change[[2]],
        verdict = pca_verdict(change[[1]], change[[2]], s$practical_margin_relative),
        validation_difference = interval$difference,
        conf_low = interval$conf_low,
        conf_high = interval$conf_high,
        mean_probability_gap = mean(gap),
        largest_probability_gap = max(gap)
      )
    }
  }
  do.call(rbind, rows)
}

bayes_coefficient_table <- function(fit, glm, level) {
  b <- bayes_flatten(fit$draws)
  tail <- (1 - level) / 2
  z <- stats::qnorm(1 - tail)
  q <- apply(b, 2, stats::quantile, probs = c(tail, 1 - tail), names = FALSE)
  data.frame(
    term = colnames(b),
    bayes_mean = colMeans(b),
    bayes_sd = apply(b, 2, stats::sd),
    bayes_low = q[1, ],
    bayes_high = q[2, ],
    glm_estimate = unname(glm$coefficients),
    glm_se = unname(glm$se),
    glm_low = unname(glm$coefficients - z * glm$se),
    glm_high = unname(glm$coefficients + z * glm$se),
    difference_in_se = unname((colMeans(b) - glm$coefficients) / glm$se),
    row.names = NULL
  )
}

# ---- Small-sample study -----------------------------------------------------------------------
bayes_small_replicate <- function(n, replicate, training, validation, predictors, s) {
  rows <- bayes_sample_rows(training$pass_status, n, s$small_seed + 10 * n + replicate)
  d <- training[rows, ]
  recipe <- bayes_recipe(d, predictors)
  X <- bayes_matrix(recipe, d)
  y <- p4_event(d$pass_status)
  V <- bayes_matrix(recipe, validation)
  actual <- p4_event(validation$pass_status)
  loss <- function(p) unname(p4_classification_metrics(actual, p)["log_loss"])
  glm <- bayes_fit_glm(X, y, s$separation_limit)
  base <- loss(bayes_glm_predict(glm, V))
  result <- data.frame(
    n = n,
    replicate = replicate,
    model = "glm",
    log_loss = base,
    glm_log_loss = base,
    separated = glm$separated,
    sampler_warning = NA
  )
  for (prior in c("weak", "tight")) {
    fit <- bayes_fit_stan(X, y, s[[paste0("prior_scale_", prior)]], s, cores = 1)
    result <- rbind(
      result,
      data.frame(
        n = n,
        replicate = replicate,
        model = paste0("bayes_", prior),
        log_loss = loss(bayes_predict(fit$draws, V, .95)$mean),
        glm_log_loss = base,
        separated = glm$separated,
        sampler_warning = max(fit$parameters$rhat) > s$max_rhat || sum(fit$chains$divergent) > 0
      )
    )
  }
  result
}

# Added after seeing the results: the frozen separation limit missed samples in which the classical
# model gives some records a risk of practically zero. This redraws the same samples and reports
# that directly; it changes no verdict.
bayes_small_extremes <- function(grid, training, validation, predictors, s, limit = 1e-6) {
  grid$near_zero_risk <- vapply(
    seq_len(nrow(grid)),
    function(i) {
      d <- training[
        bayes_sample_rows(training$pass_status, grid$n[i], s$small_seed + 10 * grid$n[i] + grid$replicate[i]),

      ]
      recipe <- bayes_recipe(d, predictors)
      p <- bayes_glm_predict(
        bayes_fit_glm(bayes_matrix(recipe, d), p4_event(d$pass_status)),
        bayes_matrix(recipe, validation)
      )
      any(p < limit | p > 1 - limit)
    },
    logical(1)
  )
  grid
}

# Repeat of the 100-student case on new samples. Added after seeing the results, so it is not part
# of the frozen protocol: an independent check on other samples gave a weaker gain than the planned
# 20. Same rule, scaled to the sample count.
BAYES_REPEAT <- list(n = 100L, replicates = 101:300)

bayes_repeat_summary <- function(small, near, s) {
  s$small_minimum_wins <- ceiling(
    s$small_minimum_wins / s$small_replicates * length(unique(small$replicate))
  )
  z <- bayes_small_summary(small, s)
  extreme <- near$replicate[near$near_zero_risk]
  z$near_zero_risk <- length(extreme)
  z$near_zero_change <- vapply(
    z$model,
    function(m) {
      v <- small[small$model == m & small$replicate %in% extreme, ]
      stats::median(v$log_loss / v$glm_log_loss - 1)
    },
    0
  )
  z
}

bayes_small_summary <- function(small, s) {
  z <- small[small$model != "glm", ]
  key <- unique(z[c("n", "model")])
  do.call(rbind, lapply(seq_len(nrow(key)), function(i) {
    v <- z[z$n == key$n[i] & z$model == key$model[i], ]
    change <- v$log_loss / v$glm_log_loss - 1
    data.frame(
      key[i, ],
      median_change = stats::median(change),
      smallest_change = min(change),
      largest_change = max(change),
      wins = sum(change < 0),
      samples = nrow(v),
      separated = sum(v$separated),
      sampler_warnings = sum(v$sampler_warning),
      helps = stats::median(change) <= -s$practical_margin_relative &&
        sum(change < 0) >= s$small_minimum_wins,
      row.names = NULL
    )
  }))
}
