# principal component analysis and matched prediction comparison.
# Rules are frozen in docs/PHASE7_ANALYSIS_PROTOCOL.md. Everything learned from data
# (medians, means, SDs, loadings, component counts) is learned from training rows only.
PCA_VARIANTS <- c("original", "pca_2", "pca_5", "pca_80", "pca_95", "pca_all")

# Read the frozen feature sets and settings; stop if any protocol file has changed.
pca_config <- function(root) {
  freeze <- utils::read.csv(
    file.path(root, "outputs/pca/protocol_freeze.csv"),
    stringsAsFactors = FALSE
  )
  if (!identical(unname(tools::md5sum(file.path(root, freeze$path))), freeze$md5)) {
    stop("Phase 7 protocol, settings or feature list changed after it was frozen", call. = FALSE)
  }
  f <- utils::read.csv(file.path(root, "config/phase7_pca_features.csv"), stringsAsFactors = FALSE)
  s <- utils::read.csv(
    file.path(root, "config/phase7_pca_settings.csv"),
    stringsAsFactors = FALSE,
    colClasses = "character"
  )
  value <- function(key) as.numeric(strsplit(s$value[s$key == key], "|", fixed = TRUE)[[1]])
  keys <- setdiff(s$key, "version")
  list(
    features = list(primary_11 = f$variable[f$primary_11], wide_17 = f$variable[f$wide_17]),
    settings = stats::setNames(lapply(keys, value), keys)
  )
}

# Keep training and validation rows only. The consumed Phase 4 test rows leave here and never
# return.
pca_development_data <- function(cohort, split) {
  if (!identical(cohort$student_id, split$student_id)) {
    stop("Split manifest does not match the cohort row for row", call. = FALSE)
  }
  list(
    training = cohort[split$partition == "train", , drop = FALSE],
    validation = cohort[split$partition == "validation", , drop = FALSE]
  )
}

# ---- Fitting and applying the PCA -------------------------------------------------------------
pca_impute <- function(object, new_data) {
  baked <- apply_preprocessor(object$preprocessor, new_data[, object$features, drop = FALSE])
  x <- as.matrix(baked[, object$features, drop = FALSE])
  rownames(x) <- NULL # Thousands of row names slow every later step and carry no information.
  x
}

pca_fit <- function(training_data, features, training_ids) {
  if (length(training_ids) != nrow(training_data) || anyDuplicated(training_ids)) {
    stop("One unique training ID per row required", call. = FALSE)
  }
  # fit_preprocessor() also applies the leakage policy and range checks.
  preprocessor <- fit_preprocessor(
    training_data,
    features,
    role = "training",
    scenario_approved = TRUE
  )
  if (any(vapply(preprocessor$parameters, `[[`, character(1), "kind") != "numeric")) {
    stop("PCA accepts numeric predictors only", call. = FALSE)
  }
  object <- structure(
    list(preprocessor = preprocessor, features = features, training_ids = training_ids),
    class = "phase7_pca"
  )
  x <- pca_impute(object, training_data)
  spread <- apply(x, 2, stats::sd)
  if (any(!is.finite(spread) | spread == 0)) {
    stop(
      "Constant training feature cannot be scaled: ",
      paste(features[spread == 0], collapse = ", "),
      call. = FALSE
    )
  }
  fit <- stats::prcomp(x, center = TRUE, scale. = TRUE)
  # The sign of a component is arbitrary; make its largest loading positive so reruns agree.
  signs <- apply(fit$rotation, 2, function(v) sign(v[which.max(abs(v))]))
  object$center <- fit$center
  object$scale <- fit$scale
  object$rotation <- sweep(fit$rotation, 2, signs, `*`)
  object$eigenvalues <- fit$sdev^2
  object$explained <- object$eigenvalues / sum(object$eigenvalues)
  object$cumulative <- cumsum(object$explained)
  object
}

pca_transform <- function(object, new_data) {
  z <- scale(pca_impute(object, new_data), center = object$center, scale = object$scale)
  scores <- z %*% object$rotation
  attr(scores, "scaled:center") <- attr(scores, "scaled:scale") <- NULL
  scores
}

# Number of components for a variant. Variance targets use the smallest sufficient number.
pca_choose_k <- function(object, variant) {
  p <- length(object$features)
  reach <- function(target) which(object$cumulative >= target - 1e-12)[1]
  switch(
    variant,
    pca_2 = 2L,
    pca_5 = 5L,
    pca_80 = reach(.80),
    pca_95 = reach(.95),
    pca_all = p,
    stop("Unknown PCA variant: ", variant, call. = FALSE)
  )
}

# ---- Matched models ---------------------------------------------------------------------------
pca_design <- function(object, data, variant) {
  x <- if (variant == "original") {
    pca_impute(object, data)
  } else {
    pca_transform(object, data)[, seq_len(pca_choose_k(object, variant)), drop = FALSE]
  }
  as.data.frame(x)
}

pca_fit_variant <- function(object, training_data, kind, variant) {
  if (!identical(training_data$student_id, object$training_ids)) {
    stop("Model rows must be the rows that trained the PCA", call. = FALSE)
  }
  d <- cbind(
    .outcome = if (kind == "regression") {
      training_data$exam_score
    } else {
      p4_event(training_data$pass_status)
    },
    pca_design(object, training_data, variant)
  )
  fit <- if (kind == "regression") {
    stats::lm(.outcome ~ ., data = d)
  } else {
    stats::glm(.outcome ~ ., data = d, family = stats::binomial())
  }
  if (anyNA(stats::coef(fit)) || (kind == "classification" && !fit$converged)) {
    stop("Model not estimable: ", kind, " ", variant, call. = FALSE)
  }
  list(
    coefficients = stats::coef(fit),
    pca = object,
    kind = kind,
    variant = variant,
    components = if (variant == "original") NA_integer_ else pca_choose_k(object, variant)
  )
}

pca_predict <- function(model, new_data) {
  x <- cbind(1, as.matrix(pca_design(model$pca, new_data, model$variant)))
  eta <- as.numeric(x %*% model$coefficients)
  if (model$kind == "regression") eta else stats::plogis(eta)
}

pca_metrics <- function(kind, data, prediction, threshold) {
  if (kind == "regression") {
    p4_regression_metrics(data$exam_score, prediction)[c("rmse", "mae", "r2")]
  } else {
    p4_classification_metrics(data$pass_status, prediction, threshold)[
      c("log_loss", "brier", "roc_auc", "pr_auc_average_precision", "fail_recall", "fail_precision")
    ]
  }
}

pca_primary_metric <- function(kind) if (kind == "regression") "rmse" else "log_loss"

# Frozen decision rule on relative changes in the primary error metric (negative = improvement).
pca_verdict <- function(cv_change, validation_change, margin) {
  change <- c(cv_change, validation_change)
  if (all(change <= -margin)) {
    "better"
  } else if (all(change >= margin)) {
    "worse"
  } else if (all(abs(change) < margin)) {
    "practically similar"
  } else {
    "mixed"
  }
}

# Paired bootstrap of (variant - original) in the primary metric, for fixed validation predictions.
pca_bootstrap_difference <- function(y, variant, original, kind, B, seed) {
  loss <- function(p) {
    if (kind == "regression") {
      (y - p)^2
    } else {
      p <- pmin(pmax(p, 1e-15), 1 - 1e-15)
      -(y * log(p) + (1 - y) * log1p(-p))
    }
  }
  total <- if (kind == "regression") function(z) sqrt(mean(z)) else mean
  a <- loss(variant)
  b <- loss(original)
  resampled <- p4_seed(seed, function() {
    replicate(B, {
      i <- sample.int(length(y), replace = TRUE)
      total(a[i]) - total(b[i])
    })
  })
  limits <- unname(stats::quantile(resampled, c(.025, .975)))
  data.frame(
    difference = total(a) - total(b),
    conf_low = limits[1],
    conf_high = limits[2],
    B = B,
    seed = seed
  )
}

# Fit every variant for one feature set on one group of rows and predict another group.
pca_evaluate_rows <- function(fit_rows, predict_rows, set, features, settings, fold) {
  object <- pca_fit(fit_rows, features, fit_rows$student_id)
  metrics <- list()
  predictions <- list()
  for (kind in c("regression", "classification")) {
    for (variant in PCA_VARIANTS) {
      model <- pca_fit_variant(object, fit_rows, kind, variant)
      p <- pca_predict(model, predict_rows)
      id <- data.frame(feature_set = set, kind = kind, variant = variant, fold = fold)
      value <- pca_metrics(kind, predict_rows, p, settings$decision_threshold)
      metrics[[length(metrics) + 1L]] <- cbind(
        id,
        components = model$components,
        data.frame(metric = names(value), value = unname(value))
      )
      predictions[[length(predictions) + 1L]] <- cbind(
        id,
        student_id = predict_rows$student_id,
        actual = if (kind == "regression") {
          predict_rows$exam_score
        } else {
          p4_event(predict_rows$pass_status)
        },
        prediction = p
      )
    }
  }
  list(pca = object, metrics = do.call(rbind, metrics), predictions = do.call(rbind, predictions))
}

pca_compare <- function(training, validation, folds, features, settings) {
  stopifnot(
    identical(training$student_id, folds$student_id),
    !length(intersect(training$student_id, validation$student_id))
  )
  cv <- list()
  oof <- list()
  fold_pca <- list()
  final <- list()
  for (set in names(features)) {
    for (f in sort(unique(folds$fold))) {
      run <- pca_evaluate_rows(
        training[folds$fold != f, ], training[folds$fold == f, ], set, features[[set]], settings, f
      )
      fold_pca[[paste(set, f)]] <- run$pca
      cv[[length(cv) + 1L]] <- run$metrics
      oof[[length(oof) + 1L]] <- run$predictions
    }
    final[[set]] <- pca_evaluate_rows(
      training, validation, set, features[[set]], settings, NA_integer_
    )
  }
  result <- list(
    cv_long = do.call(rbind, cv),
    oof = do.call(rbind, oof),
    fold_pca = fold_pca,
    final_pca = lapply(final, `[[`, "pca"),
    validation_metrics = do.call(rbind, lapply(final, `[[`, "metrics")),
    validation_predictions = do.call(rbind, lapply(final, `[[`, "predictions"))
  )
  rownames(result$validation_metrics) <- rownames(result$validation_predictions) <- NULL
  primary <- result$cv_long$metric == vapply(result$cv_long$kind, pca_primary_metric, character(1))
  result$cv <- result$cv_long[primary, ]
  result$summary <- pca_summarise(result, settings$practical_margin_relative)
  result$differences <- pca_validation_differences(result, settings)
  result
}

pca_summarise <- function(result, margin) {
  rows <- list()
  for (set in names(result$final_pca)) {
    for (kind in c("regression", "classification")) {
      metric <- pca_primary_metric(kind)
      base <- NULL
      for (variant in PCA_VARIANTS) {
        pick <- function(z) {
          z[z$feature_set == set & z$kind == kind & z$variant == variant & z$metric == metric, ]
        }
        folds <- pick(result$cv_long)
        held <- pick(result$validation_metrics)
        row <- data.frame(
          feature_set = set,
          kind = kind,
          variant = variant,
          metric = metric,
          components = held$components,
          components_cv = if (variant == "original") {
            NA_character_
          } else {
            paste(sort(unique(folds$components)), collapse = "|")
          },
          cv_mean = mean(folds$value),
          cv_sd = stats::sd(folds$value),
          validation = held$value
        )
        if (is.null(base)) base <- row
        row$cv_change <- row$cv_mean / base$cv_mean - 1
        row$validation_change <- row$validation / base$validation - 1
        row$verdict <- if (variant == "original") {
          "comparator"
        } else {
          pca_verdict(row$cv_change, row$validation_change, margin)
        }
        rows[[length(rows) + 1L]] <- row
      }
    }
  }
  do.call(rbind, rows)
}

pca_validation_differences <- function(result, settings) {
  v <- result$validation_predictions
  rows <- list()
  for (set in names(result$final_pca)) {
    for (kind in c("regression", "classification")) {
      for (variant in setdiff(PCA_VARIANTS, "original")) {
        pick <- function(name) v[v$feature_set == set & v$kind == kind & v$variant == name, ]
        a <- pick(variant)
        b <- pick("original")
        stopifnot(identical(a$student_id, b$student_id))
        rows[[length(rows) + 1L]] <- cbind(
          data.frame(
            feature_set = set,
            kind = kind,
            variant = variant,
            metric = pca_primary_metric(kind)
          ),
          pca_bootstrap_difference(
            a$actual, a$prediction, b$prediction, kind, settings$bootstrap_B,
            settings$bootstrap_seed
          )
        )
      }
    }
  }
  do.call(rbind, rows)
}

# ---- Describing the components ----------------------------------------------------------------

# What the first component would be with and without scaling. Added in portfolio Phase 06; it only
# describes and chooses nothing.
pca_scaling_check <- function(x) {
  do.call(rbind, lapply(c(FALSE, TRUE), function(scaled) {
    fit <- stats::prcomp(x, center = TRUE, scale. = scaled)
    share <- fit$rotation[, 1]^2 # Squared loadings of one component add up to 1.
    data.frame(
      scaled = scaled,
      pc1_percent = 100 * fit$sdev[1]^2 / sum(fit$sdev^2),
      strongest_input = names(which.max(share)),
      share_of_strongest = max(share),
      row.names = NULL
    )
  }))
}

# Labels list the variables that load strongly, largest first. Nothing is named by hand.
pca_component_labels <- function(rotation, minimum) {
  apply(rotation, 2, function(v) {
    strong <- which(abs(v) >= minimum)
    if (!length(strong)) return(sprintf("no loading reaches %.2f", minimum))
    strong <- strong[order(-abs(v[strong]))]
    paste0(ifelse(v[strong] > 0, "+", "-"), rownames(rotation)[strong], collapse = ", ")
  })
}

# Absolute cosine similarity between reference loadings and loadings from other fits.
pca_stability <- function(reference, others) {
  do.call(rbind, lapply(seq_along(others), function(i) {
    similarity <- abs(crossprod(reference, others[[i]]))
    data.frame(
      fold = i,
      component = seq_len(ncol(reference)),
      same_position = unname(diag(similarity)),
      best_match = unname(apply(similarity, 1, max)),
      best_match_component = unname(apply(similarity, 1, which.max))
    )
  }))
}

# Horn's parallel analysis: eigenvalues after shuffling each column independently.
pca_parallel_analysis <- function(x, B, quantile, seed) {
  z <- unname(scale(x)) # Shuffling keeps each column's mean and SD, so standardise once.
  spectrum <- function(m) {
    eigen(crossprod(m) / (nrow(m) - 1), symmetric = TRUE, only.values = TRUE)$values
  }
  observed <- spectrum(z)
  shuffled <- p4_seed(seed, function() {
    replicate(B, spectrum(apply(z, 2, function(v) v[sample.int(length(v))])))
  })
  threshold <- unname(apply(shuffled, 1, stats::quantile, probs = quantile))
  above <- observed > threshold
  data.frame(
    component = seq_along(observed),
    eigenvalue = observed,
    shuffled_threshold = threshold,
    retained = if (all(above)) length(above) else which(!above)[1] - 1L
  )
}
