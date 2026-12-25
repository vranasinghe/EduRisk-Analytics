# The step `comparison`: fit the new models, collect the saved ones and score all of them on the
# same validation records.
load_comparison_modules <- function(root, envir = parent.frame()) {
  source(file.path(root, "R/pca_pipeline.R"), local = envir)
  load_pca_modules(root, envir = envir)
  for (f in c(
    "11_decision_theory.R", "review_pipeline.R", "model_comparison.R", "comparison_reporting.R"
  )) {
    sys.source(file.path(root, "R", f), envir = envir)
  }
}

# One fitted model with a function that predicts new records.
compare_new_model <- function(training, predictors, kind, model) {
  if (model == "full_curved") {
    object <- compare_fit_curved(training, predictors)
    return(list(
      inputs = predictors,
      coefficients = length(stats::coef(object$fit)) - 1L,
      fit = object$fit,
      object = object,
      predict = function(new) compare_predict_curved(object, new)
    ))
  }
  inputs <- if (model == "full") {
    predictors
  } else {
    compare_choose(training, predictors, kind, sub("inputs_", "", model))
  }
  object <- p4_fit_candidate(training, inputs, kind, "full")
  list(
    inputs = inputs,
    coefficients = length(stats::coef(object$fit)) - 1L,
    fit = object$fit,
    object = object,
    predict = function(new) p4_predict(object, new[, inputs, drop = FALSE])
  )
}

COMPARE_NEW <- list(
  regression = c("inputs_aic", "inputs_bic", "full_curved"),
  classification = c("inputs_aic", "inputs_bic")
)

compare_actual <- function(kind, d) {
  if (kind == "regression") d$exam_score else p4_event(d$pass_status)
}

# Fit the new models in every fold and on all training records.
compare_run_new <- function(training, folds, predictors) {
  stopifnot(identical(training$student_id, folds$student_id))
  cv <- list()
  chosen <- list()
  final <- list()
  for (kind in names(COMPARE_NEW)) {
    for (model in COMPARE_NEW[[kind]]) {
      for (f in sort(unique(folds$fold))) {
        left_out <- training[folds$fold == f, ]
        z <- compare_new_model(training[folds$fold != f, ], predictors, kind, model)
        error <- compare_error(kind, compare_actual(kind, left_out), z$predict(left_out))
        cv[[length(cv) + 1L]] <- data.frame(kind = kind, model = model, fold = f, error = error)
        chosen[[paste(kind, model, f)]] <- z$inputs
      }
      final[[paste(kind, model)]] <- compare_new_model(training, predictors, kind, model)
      cat("Fitted:", kind, model, "\n")
    }
  }
  list(cv = do.call(rbind, cv), chosen = chosen, final = final)
}

# Validation predictions of every model, in the same order of records.
compare_predictions <- function(root, developed, new, validation) {
  id <- validation$student_id
  p <- list()
  for (kind in c("regression", "classification")) {
    for (model in names(developed$models[[kind]])) {
      object <- developed$models[[kind]][[model]]
      p[[paste(kind, model)]] <- p4_predict(object, validation[, object$recipe$predictors, drop = FALSE])
    }
  }
  for (name in names(new$final)) p[[name]] <- new$final[[name]]$predict(validation)
  pca <- readRDS(file.path(root, "outputs/pca/predictions.rds"))$validation_predictions
  pca <- pca[pca$feature_set == "primary_11", ]
  for (kind in c("regression", "classification")) {
    for (variant in c("original", "pca_5", "pca_95")) {
      z <- pca[pca$kind == kind & pca$variant == variant, ]
      p[[paste(kind, sub("original", "inputs_11", variant))]] <- z$prediction[match(id, z$student_id)]
    }
  }
  bayes <- readRDS(file.path(root, "outputs/bayesian/predictions.rds"))
  bayes <- bayes[bayes$evaluation == "validation" & bayes$model == "bayes_weak", ]
  for (set in c("core_4", "full_36")) {
    z <- bayes[bayes$predictors == set, ]
    name <- if (set == "core_4") "bayes_4" else "bayes_36"
    p[[paste("classification", name)]] <- z$probability[match(id, z$student_id)]
  }
  stopifnot(!anyNA(unlist(p)), all(lengths(p) == length(id)))
  p
}

compare_sizes <- function(root, developed, new) {
  rows <- list()
  add <- function(kind, model, inputs, coefficients, records) {
    rows[[length(rows) + 1L]] <<- data.frame(kind, model, inputs, coefficients, training_records = records)
  }
  for (kind in c("regression", "classification")) {
    for (model in names(developed$models[[kind]])) {
      object <- developed$models[[kind]][[model]]
      used <- setdiff(names(stats::coef(object$fit)), "(Intercept)")
      map <- object$recipe$column_map
      n <- length(unique(map$variable[map$column %in% used]))
      add(kind, model, n, length(used), length(object$training_ids))
    }
  }
  n <- length(developed$final_regression$training_ids)
  for (name in names(new$final)) {
    part <- strsplit(name, " ")[[1]]
    add(part[1], part[2], length(new$final[[name]]$inputs), new$final[[name]]$coefficients, n)
  }
  pca <- utils::read.csv(file.path(root, "outputs/pca/comparison_summary.csv"))
  for (kind in c("regression", "classification")) {
    add(kind, "inputs_11", 11, 11, n)
    for (v in c("pca_5", "pca_95")) {
      k <- pca$components[pca$feature_set == "primary_11" & pca$kind == kind & pca$variant == v]
      add(kind, v, 11, k, n)
    }
  }
  b <- utils::read.csv(file.path(root, "outputs/bayesian/parameters.csv"))
  sample <- nrow(utils::read.csv(file.path(root, "outputs/bayesian/sample_ids.csv")))
  for (set in c("core_4", "full_36")) {
    terms <- unique(b$term[b$predictors == set])
    add(
      "classification", if (set == "core_4") "bayes_4" else "bayes_36",
      if (set == "core_4") 4 else 36, sum(terms != "(Intercept)"), sample
    )
  }
  do.call(rbind, rows)
}

COMPARE_ORDER <- c(
  "mean", "majority", "previous", "pca_5", "pca_95", "inputs_11", "full", "step_aic", "inputs_aic",
  "inputs_bic", "full_curved", "bayes_4", "bayes_36"
)

compare_table <- function(root, developed, new, p, sizes, validation, s) {
  old <- developed$selection
  pca <- utils::read.csv(file.path(root, "outputs/pca/comparison_summary.csv"))
  pca <- pca[pca$feature_set == "primary_11", ]
  cv <- rbind(
    data.frame(kind = old$kind, model = old$configuration, cv_mean = old$cv_mean, cv_sd = old$cv_sd),
    data.frame(
      kind = pca$kind, model = sub("original", "inputs_11", pca$variant),
      cv_mean = pca$cv_mean, cv_sd = pca$cv_sd
    ),
    do.call(rbind, lapply(split(new$cv, paste(new$cv$kind, new$cv$model)), function(d) {
      data.frame(kind = d$kind[1], model = d$model[1], cv_mean = mean(d$error), cv_sd = stats::sd(d$error))
    }))
  )
  bayes <- utils::read.csv(file.path(root, "outputs/bayesian/comparison.csv"))
  rows <- lapply(seq_len(nrow(sizes)), function(i) {
    kind <- sizes$kind[i]
    model <- sizes$model[i]
    y <- compare_actual(kind, validation)
    mine <- p[[paste(kind, model)]]
    base <- p[[paste(kind, "full")]]
    k <- match(paste(kind, model), paste(cv$kind, cv$model))
    kb <- match(paste(kind, "full"), paste(cv$kind, cv$model))
    row <- data.frame(
      sizes[i, ],
      validation_records = length(y),
      cv_mean = cv$cv_mean[k],
      cv_sd = cv$cv_sd[k],
      validation = compare_error(kind, y, mine)
    )
    row$cv_change <- row$cv_mean / cv$cv_mean[kb] - 1
    row$validation_change <- row$validation / compare_error(kind, y, base) - 1
    if (grepl("^bayes", model)) {
      b <- bayes[bayes$model == "bayes_weak" & bayes$predictors == if (model == "bayes_4") "core_4" else "full_36", ]
      row$compared_with <- "same inputs and records, classical"
      row[c("difference", "conf_low", "conf_high")] <- b[c("validation_difference", "conf_low", "conf_high")]
      row$verdict <- b$verdict
    } else {
      d <- pca_bootstrap_difference(y, mine, base, kind, s$bootstrap_B, s$bootstrap_seed)
      row$compared_with <- "full"
      row[c("difference", "conf_low", "conf_high")] <- d[c("difference", "conf_low", "conf_high")]
      row$verdict <- if (model == "full") {
        "comparison model"
      } else {
        pca_verdict(row$cv_change, row$validation_change, s$margin_relative)
      }
    }
    row$synthetic <- TRUE
    list(row = row, scores = cbind(kind = kind, model = model, compare_scores(kind, y, mine, s), synthetic = TRUE))
  })
  o <- order(sizes$kind != "regression", match(sizes$model, COMPARE_ORDER))
  main <- do.call(rbind, lapply(rows[o], `[[`, "row"))
  rownames(main) <- NULL
  scores <- lapply(c(regression = "regression", classification = "classification"), function(k) {
    do.call(rbind, lapply(rows[o][main$kind == k], `[[`, "scores"))
  })
  list(main = main, scores = scores)
}

# Which whole inputs were chosen, how often in the folds, and how the saved model split them.
compare_input_table <- function(developed, new) {
  rows <- lapply(c("regression", "classification"), function(kind) {
    full <- developed$models[[kind]]$full
    z <- compare_input_loss(full)
    saved <- names(stats::coef(developed[[paste0("final_", kind)]]$fit))
    map <- full$recipe$column_map
    z$columns_saved_model <- vapply(z$input, function(v) sum(map$column[map$variable == v] %in% saved), 0L)
    for (rule in c("aic", "bic")) {
      model <- paste0("inputs_", rule)
      z[[paste0("final_", rule)]] <- z$input %in% new$final[[paste(kind, model)]]$inputs
      picked <- unlist(new$chosen[paste(kind, model, 1:5)])
      z[[paste0("folds_", rule)]] <- vapply(z$input, function(v) sum(picked == v), 0L)
    }
    data.frame(kind = kind, z, synthetic = TRUE, row.names = NULL)
  })
  do.call(rbind, rows)
}

# Share of marks inside the 95% range, for the saved range and for one that follows the spread.
compare_ranges <- function(developed, training, validation, s) {
  marks <- developed$final_regression
  oof <- developed$cv$oof
  oof <- oof[oof$kind == "regression" & oof$configuration == marks$configuration, ]
  rule <- compare_range_rule(oof$actual, oof$prediction, s$range_level)
  z <- predict_exam_score(marks, validation[, marks$recipe$predictors, drop = FALSE])
  half <- list(saved = (z$upper - z$lower) / 2, following = compare_range_half(rule, z$estimate))
  part <- list(all = rep(TRUE, nrow(z)), low = z$estimate < s$low_estimate, rest = z$estimate >= s$low_estimate)
  do.call(rbind, lapply(names(half), function(r) {
    do.call(rbind, lapply(names(part), function(g) {
      i <- part[[g]]
      ci <- inf_wilson(sum(abs(validation$exam_score - z$estimate)[i] <= half[[r]][i]), sum(i))
      data.frame(
        range = r, estimates = g, records = sum(i),
        inside = mean(abs(validation$exam_score - z$estimate)[i] <= half[[r]][i]),
        conf_low = ci[1], conf_high = ci[2], average_width = 2 * mean(half[[r]][i]), synthetic = TRUE
      )
    }))
  }))
}

# Fitting times on one computer. They are measured once and then kept, so that results stay the same.
compare_timing <- function(root, training, predictors, features) {
  path <- file.path(root, "outputs/comparison/timing.csv")
  if (file.exists(path)) return(utils::read.csv(path))
  seconds <- function(f) round(system.time(f(), gcFirst = TRUE)[["elapsed"]], 2)
  row <- function(kind, model, s) data.frame(kind = kind, model = model, fit_seconds = s)
  rows <- list()
  for (kind in c("regression", "classification")) {
    old <- c(if (kind == "regression") c("mean", "step_aic") else "majority", "previous", "full")
    for (m in old) {
      rows[[length(rows) + 1L]] <- row(kind, m, seconds(function() p4_fit_candidate(training, predictors, kind, m)))
    }
    for (m in COMPARE_NEW[[kind]]) {
      rows[[length(rows) + 1L]] <- row(kind, m, seconds(function() compare_new_model(training, predictors, kind, m)))
    }
    for (v in c("original", "pca_5", "pca_95")) {
      rows[[length(rows) + 1L]] <- row(kind, sub("original", "inputs_11", v), seconds(function() {
        pca_fit_variant(pca_fit(training, features, training$student_id), training, kind, v)
      }))
    }
  }
  b <- utils::read.csv(file.path(root, "outputs/bayesian/timing.csv"))
  rows <- c(rows, list(
    row("classification", "bayes_4", b$bayes_seconds[b$predictors == "core_4"]),
    row("classification", "bayes_36", b$bayes_seconds[b$predictors == "full_36"])
  ))
  z <- do.call(rbind, rows)
  write_table(z, path)
  z
}

run_comparison <- function(root) {
  load_comparison_modules(root, envir = globalenv())
  require_project_package("ggplot2")
  out <- file.path(root, "outputs/comparison")
  s <- compare_config(root)
  read <- function(path) utils::read.csv(file.path(root, "outputs", path))
  records <- readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))
  split <- read("models/split_manifest.csv")
  parts <- pca_development_data(records, split)
  rm(records)
  training <- parts$training
  validation <- parts$validation
  folds <- read("models/fold_manifest.csv")
  contract <- predictive_contract()
  predictors <- contract$variable[contract$retrospective_eligible]
  developed <- readRDS(file.path(root, "outputs/models/development.rds"))
  new <- compare_run_new(training, folds, predictors)
  p <- compare_predictions(root, developed, new, validation)
  sizes <- compare_sizes(root, developed, new)
  result <- compare_table(root, developed, new, p, sizes, validation, s)
  inputs <- compare_input_table(developed, new)
  categories <- rbind(
    compare_all_categories(developed$models$regression$full, training),
    compare_all_categories(developed$final_classification, training)
  )
  categories$synthetic <- TRUE
  ranges <- compare_ranges(developed, training, validation, s)
  curve <- data.frame(
    model = c("step_aic", "full", "inputs_aic", "inputs_bic", "full_curved"),
    curve_left = c(
      review_curve_gain(developed$final_regression$fit),
      review_curve_gain(developed$models$regression$full$fit),
      vapply(COMPARE_NEW$regression, function(m) review_curve_gain(new$final[[paste("regression", m)]]$fit), 0)
    ),
    synthetic = TRUE
  )
  squares <- compare_square_effects(new$final[["regression full_curved"]]$object)
  features <- pca_config(root)$features$primary_11
  timing <- compare_timing(root, training, predictors, features)
  same <- function(kind, model) {
    again <- p4_fit_candidate(training, predictors, kind, model)
    old <- developed$models[[kind]][[model]]
    isTRUE(all.equal(stats::coef(again$fit), stats::coef(old$fit), tolerance = 1e-9))
  }
  checks <- data.frame(
    check = c(
      "Records used are only training and validation records",
      "Fitting the marks model with all inputs again gives the saved coefficients",
      "Fitting the saved marks model again gives the saved coefficients",
      "Fitting the saved failure model again gives the saved coefficients",
      "Validation errors of the saved models are repeated exactly"
    ),
    passed = c(
      all(split$partition[match(training$student_id, split$student_id)] == "train") &&
        all(split$partition[match(validation$student_id, split$student_id)] == "validation"),
      same("regression", "full"),
      same("regression", "step_aic"),
      same("classification", "full"),
      isTRUE(all.equal(
        result$main$validation[match(
          paste(developed$selection$kind, developed$selection$configuration),
          paste(result$main$kind, result$main$model)
        )],
        developed$selection$validation,
        tolerance = 1e-12
      ))
    )
  )
  tables <- list(
    model_comparison = result$main,
    scores_marks = result$scores$regression,
    scores_failure = result$scores$classification,
    fold_errors = data.frame(new$cv, synthetic = TRUE),
    input_choice = inputs,
    category_effects = categories,
    range_check = ranges,
    curve_check = curve,
    square_effects = squares,
    checks = checks
  )
  for (name in names(tables)) write_table(tables[[name]], file.path(out, paste0(name, ".csv")))
  if (!all(checks$passed)) stop("A check of the model comparison failed; see checks.csv", call. = FALSE)
  tables$timing <- timing
  compare_write(root, tables, s)
  cat("Model comparison:", nrow(result$main), "models on the same", nrow(validation), "validation records.\n")
  invisible(tables)
}
