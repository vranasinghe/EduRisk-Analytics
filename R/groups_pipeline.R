# The step `groups`: mistakes by group of students, use of background information, signs of leaks.
load_group_modules <- function(root, envir = parent.frame()) {
  source(file.path(root, "R/comparison_pipeline.R"), local = envir)
  load_comparison_modules(root, envir = envir)
  for (f in c("group_check.R", "groups_reporting.R")) sys.source(file.path(root, "R", f), envir = envir)
}

# Records with the saved risks of the Bayesian model. The test part is dropped first.
group_load_data <- function(root) {
  records <- readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))
  split <- utils::read.csv(file.path(root, "outputs/models/split_manifest.csv"))
  d <- pca_development_data(records, split)
  p <- readRDS(file.path(root, "outputs/bayesian/predictions.rds"))
  p <- p[p$predictors == "full_36" & p$model == "bayes_weak", ]
  part <- function(name, from) {
    q <- p[p$evaluation == name, ]
    z <- from[match(q$student_id, from$student_id), ]
    stopifnot(!anyNA(z$student_id), identical(as.integer(q$actual), p4_event(z$pass_status)))
    list(data = z, risk = q$probability, failed = q$actual)
  }
  list(
    training = d$training,
    parts = list(
      validation = part("validation", d$validation),
      unused_training = part("unused_training", d$training)
    )
  )
}

group_by_input <- function(labels, f) {
  do.call(rbind, lapply(names(labels), function(v) {
    z <- f(labels[[v]])
    if (nrow(z)) data.frame(input = v, z)
  }))
}

# The classical failure model with fewer inputs, in the saved folds and on validation records.
group_fewer_inputs <- function(training, folds, validation, predictors, labels, s, bootstrap) {
  stopifnot(identical(training$student_id, folds$student_id))
  sets <- list(
    all_inputs = predictors,
    no_background = setdiff(predictors, names(GROUP_INPUTS)),
    no_doubtful_timing = setdiff(predictors, GROUP_DOUBTFUL)
  )
  fit <- function(d, inputs, new) {
    object <- p4_fit_candidate(d, inputs, "classification", "full")
    p4_predict(object, new[, inputs, drop = FALSE])
  }
  y <- p4_event(validation$pass_status)
  loss <- function(d, p) compare_error("classification", p4_event(d$pass_status), p)
  risks <- lapply(sets, function(v) fit(training, v, validation))
  rows <- lapply(names(sets), function(name) {
    fold_error <- vapply(sort(unique(folds$fold)), function(f) {
      left_out <- training[folds$fold == f, ]
      loss(left_out, fit(training[folds$fold != f, ], sets[[name]], left_out))
    }, 0)
    change <- pca_bootstrap_difference(
      y, risks[[name]], risks$all_inputs, "classification", bootstrap$bootstrap_B, bootstrap$bootstrap_seed
    )
    d <- decision_summary(y, risks[[name]] >= s$cutoff, s$cost_missed_failure, s$cost_false_alert)
    data.frame(
      model = name, inputs = length(sets[[name]]), cv_mean = mean(fold_error),
      validation = loss(validation, risks[[name]]), difference = change$difference,
      conf_low = change$conf_low, conf_high = change$conf_high,
      roc_auc = p4_classification_metrics(y, risks[[name]])[["roc_auc"]],
      recall = d$recall, alert_share = d$alert_share
    )
  })
  z <- do.call(rbind, rows)
  z$cv_change <- z$cv_mean / z$cv_mean[1] - 1
  z$validation_change <- z$validation / z$validation[1] - 1
  z$verdict <- c("comparison model", mapply(pca_verdict, z$cv_change[-1], z$validation_change[-1], s$margin_relative))
  gaps <- do.call(rbind, lapply(c("all_inputs", "no_background"), function(name) {
    data.frame(model = name, group_by_input(labels, function(g) group_gaps(y, risks[[name]], g, s)))
  }))
  list(models = z, gaps = gaps)
}

# How well each input alone ranks failing students. A leak would stand out.
group_leak_search <- function(training, validation, predictors, s) {
  y <- p4_event(validation$pass_status)
  auc <- function(p) p4_classification_metrics(y, p)[["roc_auc"]]
  alone <- vapply(predictors, function(v) {
    auc(p4_predict(p4_fit_candidate(training, v, "classification", "full"), validation[, v, drop = FALSE]))
  }, 0)
  control <- auc(1 - validation$questions_correct / 100)
  z <- data.frame(
    input = c(predictors, "questions_correct"), used = c(rep(TRUE, length(predictors)), FALSE),
    roc_auc = c(alone, control), row.names = NULL
  )
  z$flagged <- z$roc_auc >= s$leak_auc
  z[order(-z$roc_auc), ]
}

run_groups <- function(root) {
  load_group_modules(root, envir = globalenv())
  require_project_package("ggplot2")
  out <- file.path(root, "outputs/groups")
  s <- group_config(root)
  data <- group_load_data(root)
  labels <- lapply(data$parts, function(z) group_labels(z$data))
  each <- function(f) lapply(names(data$parts), function(k) {
    z <- data$parts[[k]]
    data.frame(records = k, group_by_input(labels[[k]], function(g) f(z$failed, z$risk, g, s)))
  })
  rates <- do.call(rbind, each(group_rates))
  gaps <- lapply(each(group_gaps), group_judge, s = s)
  gaps[[1]]$confirmed <- group_confirm(gaps[[1]], gaps[[2]])
  gaps[[2]]$confirmed <- NA
  validation <- data$parts$validation$data
  contract <- predictive_contract()
  predictors <- contract$variable[contract$retrospective_eligible]
  folds <- utils::read.csv(file.path(root, "outputs/models/fold_manifest.csv"))
  fewer <- group_fewer_inputs(
    data$training, folds, validation, predictors, labels$validation, s, compare_config(root)
  )
  marks <- readRDS(file.path(root, "outputs/models/linear_model.rds"))
  estimate <- predict_exam_score(marks, validation[, marks$recipe$predictors, drop = FALSE])
  tables <- list(
    group_rates = rates,
    group_gaps = do.call(rbind, gaps),
    group_marks = group_by_input(labels$validation, function(g) group_marks(validation$exam_score, estimate, g, s)),
    fewer_inputs = fewer$models,
    fewer_inputs_gaps = fewer$gaps,
    leak_search = group_leak_search(data$training, validation, predictors, s)
  )
  for (name in names(tables)) {
    tables[[name]]$synthetic <- TRUE
    rownames(tables[[name]]) <- NULL
    write_table(tables[[name]], file.path(out, paste0(name, ".csv")))
  }
  group_write(root, tables, s)
  cat("Groups:", nrow(gaps[[1]]), "comparisons on", nrow(validation), "validation records.\n")
  invisible(tables)
}
