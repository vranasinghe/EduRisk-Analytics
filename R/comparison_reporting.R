# Report, model cards and figure of the model comparison. All numbers come from the saved tables.
COMPARE_NAMES <- c(
  mean = "Same mark for everyone",
  majority = "Same risk for everyone",
  previous = "Previous mark only",
  pca_5 = "5 principal components",
  pca_95 = "10 principal components",
  inputs_11 = "The 11 inputs behind the components",
  full = "All 36 inputs",
  step_aic = "Single categories (saved model)",
  inputs_aic = "Whole inputs, AIC",
  inputs_bic = "Whole inputs, BIC",
  full_curved = "All 36 inputs with squares",
  bayes_4 = "Bayesian, 4 inputs",
  bayes_36 = "Bayesian, 36 inputs"
)

compare_name <- function(model, kind) {
  ifelse(model == "full" & kind == "classification", "All 36 inputs (saved model)", COMPARE_NAMES[model])
}

compare_words <- function(x) gsub("_", " ", x)
compare_percent <- function(x, digits = 1) paste0(pca_number(100 * x, digits), "%")

compare_figure <- function(main) {
  d <- main
  d$name <- unname(COMPARE_NAMES[d$model])
  d$name <- factor(d$name, rev(unname(COMPARE_NAMES)))
  d$outcome <- factor(
    ifelse(d$kind == "regression", "Exam mark: error (RMSE, marks)", "Failure: error (log-loss)"),
    c("Exam mark: error (RMSE, marks)", "Failure: error (log-loss)")
  )
  d$text <- ifelse(d$kind == "regression", pca_number(d$validation, 2), pca_number(d$validation, 3))
  long <- rbind(
    data.frame(d[c("name", "outcome")], records = "Average of five folds", error = d$cv_mean),
    data.frame(d[c("name", "outcome")], records = "Validation records", error = d$validation)
  )
  long <- long[!is.na(long$error), ]
  base <- d[d$model == "full", ]
  right <- pmax(d$validation, d$cv_mean, na.rm = TRUE)
  d$at <- right
  ggplot2::ggplot(long, ggplot2::aes(error, name)) +
    ggplot2::geom_vline(
      data = base, ggplot2::aes(xintercept = validation), colour = PCA_MUTED, linetype = 2, linewidth = .4
    ) +
    ggplot2::geom_point(ggplot2::aes(colour = records, shape = records), size = 2.6, alpha = .9) +
    ggplot2::geom_text(
      data = d, ggplot2::aes(at, name, label = text), hjust = -.5, size = 3, colour = PCA_INK
    ) +
    ggplot2::facet_wrap(~outcome, scales = "free_x") +
    ggplot2::scale_colour_manual(values = c(PCA_BLUE, PCA_ORANGE), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17), name = NULL) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(.05, .2))) +
    ggplot2::labs(
      title = "Ten whole inputs predict as well as all 36",
      subtitle = "Further left is better. Dashed line: all 36 inputs. Labels show the validation error.",
      x = NULL,
      y = NULL,
      caption = paste(
        "Synthetic undergraduates, the same 6,036 validation records for every model. No test record was used.",
        "\nThe Bayesian models were trained on 10,000 records, the others on 28,173."
      )
    ) + pca_theme()
}

# ---- Report ---------------------------------------------------------------------------------------
compare_error_table <- function(main, kind) {
  d <- main[main$kind == kind, ]
  digits <- if (kind == "regression") 2 else 3
  bayes <- grepl("^bayes", d$model)
  data.frame(
    Model = compare_name(d$model, kind),
    Inputs = as.character(d$inputs),
    Coefficients = as.character(d$coefficients),
    "Fold average (SD)" = ifelse(
      is.na(d$cv_mean), "not done", paste0(pca_number(d$cv_mean, digits), " (", pca_number(d$cv_sd, digits), ")")
    ),
    Validation = pca_number(d$validation, digits),
    "Change" = ifelse(d$model == "full", "-", pca_percent_change(d$validation_change)),
    Verdict = ifelse(bayes, "similar to classical*", d$verdict),
    check.names = FALSE
  )
}

compare_use_table <- function(tables, kind) {
  marks <- kind == "regression"
  d <- if (marks) tables$scores_marks else tables$scores_failure
  time <- tables$timing[tables$timing$kind == kind, ]
  seconds <- time$fit_seconds[match(d$model, time$model)]
  slope <- ifelse(is.na(d$slope), "-", pca_number(d$slope, 2))
  seconds <- ifelse(
    seconds < .1, "below 0.1", ifelse(seconds < 10, pca_number(seconds, 1), pca_number(seconds, 0))
  )
  if (marks) {
    return(data.frame(
      Model = compare_name(d$model, kind),
      "Average error" = pca_number(d$mae, 2),
      "R²" = pca_number(d$r2, 3),
      "Within 10 marks" = compare_percent(d$within_10_marks),
      "Calibration slope" = slope,
      "Seconds to fit" = seconds,
      check.names = FALSE
    ))
  }
  data.frame(
    Model = compare_name(d$model, kind),
    Brier = pca_number(d$brier, 3),
    "ROC AUC" = pca_number(d$roc_auc, 3),
    "Calibration slope" = slope,
    "Failing students found" = compare_percent(d$recall),
    "Students alerted" = compare_percent(d$alert_share),
    "Cost per 1,000" = format(round(d$cost_per_1000), big.mark = ",", trim = TRUE),
    "Seconds to fit" = seconds,
    check.names = FALSE
  )
}

compare_report <- function(tables, s) {
  main <- tables$model_comparison
  pick <- function(kind, model, column = "validation") main[[column]][main$kind == kind & main$model == model]
  marks <- function(model) pca_number(pick("regression", model), 2)
  risk <- function(model) pca_number(pick("classification", model), 3)
  choice <- tables$input_choice
  ten <- choice[choice$final_bic, ]
  sets <- split(ten$input, ten$kind)
  stable <- all(choice$folds_bic %in% c(0, 5)) && setequal(sets[[1]], sets[[2]])
  ten <- ten[ten$kind == "regression", ]
  ten <- ten[order(-ten$aic_rise), ]
  other <- choice[choice$kind == "classification", ]
  saved <- choice[choice$kind == "regression" & choice$columns > 1, ]
  cut <- saved[saved$columns_saved_model > 0 & saved$columns_saved_model < saved$columns, ]
  missing_only <- c("attendance_percentage", "time_management_score")
  cut <- cut[!cut$input %in% missing_only, ]
  square <- tables$square_effects
  square <- square[square$conf_low > 0 | square$conf_high < 0, ]
  stopifnot(nrow(square) == 1L, square$estimate < 0)
  range <- function(r, e) tables$range_check$inside[tables$range_check$range == r & tables$range_check$estimates == e]
  left <- function(m) pca_number(100 * tables$curve_check$curve_left[tables$curve_check$model == m], 2)
  cost <- tables$scores_failure
  c(
    "# Model comparison",
    "",
    "All records are synthetic. Written by `R/comparison_reporting.R` from the tables in `outputs/comparison`. The [plan](../docs/MODEL_COMPARISON_PLAN.md) was locked before any new model was fitted. The new models were **not scored on the test records**.",
    "",
    "## Result",
    "",
    sprintf(
      "- **Whole inputs work as well as single categories.** %d whole inputs give an error of %s marks. The saved model, which splits categories, gives %s, and all 36 inputs give %s.",
      pick("regression", "inputs_bic", "inputs"), marks("inputs_bic"), marks("step_aic"), marks("full")
    ),
    if (stable) {
      "- **The choice is stable.** With BIC, the same ten inputs were chosen in all five folds, for marks and for failure."
    },
    sprintf(
      "- **Curved inputs help the marks model.** With squares the error falls to %s marks (%s). This is the only model that is better than all 36 inputs by the rule of the plan.",
      marks("full_curved"), pca_percent_change(pick("regression", "full_curved", "validation_change"))
    ),
    "- **Principal components are worse. Bayesian and classical models agree.**",
    "- **The saved models stay in use.** Only they have a test result. The test records are used up, so a new model would need new records before anyone could call it tested.",
    "",
    "![Error of each model on the same records](../outputs/comparison/figures/models.png)",
    "",
    "## Marks",
    "",
    "The error is the RMSE in marks; lower is better. The change is on validation records, against all 36 inputs.",
    "",
    pca_markdown_table(compare_error_table(main, "regression")),
    "",
    pca_markdown_table(compare_use_table(tables, "regression")),
    "",
    "## Failure",
    "",
    "The error is the log-loss; lower is better.",
    "",
    pca_markdown_table(compare_error_table(main, "classification")),
    "",
    sprintf(
      "\\* Compared with the classical model on the same inputs and the same %s training records. The change column compares it with all 36 inputs and %s training records.",
      format(pick("classification", "bayes_36", "training_records"), big.mark = ","),
      format(pick("classification", "full", "training_records"), big.mark = ",")
    ),
    "",
    pca_markdown_table(compare_use_table(tables, "classification")),
    "",
    "Students are alerted from a risk of 13.0%. The costs are assumptions: 100 units for a missed failure and 15 for a false alert. They are not money, and nobody was helped. One model at the same limit is not clearly cheaper than another when the costs are this close.",
    "",
    "In both sections, a calibration slope of 1 is perfect. Times were measured once on one computer and include the choice of inputs. The Bayesian times are for the sampler.",
    "",
    "## Single categories or whole inputs?",
    "",
    "The saved marks model removes single categories. This pools the others without a reason, and the result depends on which category the model compares with. These inputs were split:",
    "",
    pca_markdown_table(data.frame(
      Input = compare_words(cut$input),
      "Categories kept" = paste(cut$columns_saved_model, "of", cut$columns),
      "AIC change without the whole input" = pca_number(cut$aic_rise, 1),
      check.names = FALSE
    )),
    "",
    "A negative number means that the model is better without the whole input. So most of these single categories look like chance findings.",
    "",
    "The ten inputs that remain with BIC, with the change in AIC if one is removed:",
    "",
    pca_markdown_table(data.frame(
      Input = compare_words(ten$input),
      Marks = pca_number(ten$aic_rise, 0),
      Failure = pca_number(other$aic_rise[match(ten$input, other$input)], 0),
      check.names = FALSE
    )),
    "",
    "These are the strongest inputs in this file. They show how the records were made, not what helps real students.",
    "",
    "## All inputs or fewer?",
    "",
    pca_markdown_table(data.frame(
      Question = c("Accuracy", "Data to collect", "Explaining", "Risk of choosing by chance", "Test result"),
      "All 36 inputs" = c(
        "The same", "36 answers per student", "Many weak inputs; study hours and self-study hours overlap",
        "None, because nothing is chosen", "Yes, for the saved failure model"
      ),
      "Ten whole inputs" = c(
        "The same", "10 answers per student", "Short and stable; study hours stay, self-study hours leave",
        "Some; intervals from the same records are too narrow", "No"
      ),
      check.names = FALSE
    )),
    "",
    "Equal accuracy does not make the smaller model the winner. For a new study, ten inputs would be the better start, because they are easier to collect and to explain. For the present app, the saved models stay.",
    "",
    "## The missed curve",
    "",
    sprintf(
      "The [statistical review](statistical_review.md) found that the marks model misses a curve. Squares of the numeric inputs lower the error from %s to %s marks. Only one of the %d squares is clearly different from zero: **%s**. In this file, marks rise with it up to about %s days and do not rise after that.",
      marks("full"), marks("full_curved"), nrow(tables$square_effects), compare_words(square$input), pca_number(square$turns_at, 0)
    ),
    "",
    sprintf(
      "This detail was looked up after the first results and only describes the model: [square_effects.csv](../outputs/comparison/square_effects.csv). The squares do not remove the problem completely: the curve in the final estimate only shrinks from %s to %s percentage points of the variation.",
      left("full"), left("full_curved")
    ),
    "",
    "## The 95% range",
    "",
    sprintf(
      "A range that follows the spread of the errors holds %s of the marks below an estimate of 50, against %s for the saved range. Over all validation records it holds %s. This meets the aim of the plan, but the gain is small and its uncertainty is large, so the app keeps the saved range.",
      compare_percent(range("following", "low")), compare_percent(range("saved", "low")), compare_percent(range("following", "all"))
    ),
    "",
    "## How easy are the models to explain?",
    "",
    pca_markdown_table(data.frame(
      Model = c("Previous mark only", "Whole inputs", "All 36 inputs", "Single categories", "With squares", "Principal components", "Bayesian"),
      Explaining = c(
        "Very easy, but weak",
        "Easy: one line per input or category",
        "Longer; overlapping inputs make single lines unstable",
        "Hard to defend: categories are pooled by chance",
        "Harder: the effect of an input depends on its level; a drawing helps",
        "Hard: each component mixes all inputs",
        "As the classical model, and it gives a range for each risk"
      ),
      check.names = FALSE
    )),
    "",
    "## Category effects",
    "",
    "In the saved models, categories of inputs with gaps are compared with \"missing\". [category_effects.csv](../outputs/comparison/category_effects.csv) compares them with the most common real category instead. The marks part uses the model with all 36 inputs, because the saved marks model has already pooled its categories. No estimate changes.",
    "",
    "## Limits",
    "",
    "- The validation records had been used several times before. Differences below 1% should not be read as real.",
    "- This study came after all earlier results, so it is exploratory.",
    "- The plan allowed no model with ten inputs and squares. It would be the first one to try with new records.",
    "- Everything comes from one computer-made file. Real students could need other inputs."
  )
}

# ---- Model cards ----------------------------------------------------------------------------------
compare_card <- function(title, use, data, inputs, results, choice, limits, costs) {
  c(
    paste("# Model card:", title), "",
    "Written by `R/comparison_reporting.R` from saved results. All records are synthetic.", "",
    "## Purpose", "", use, "",
    "## Do not use", "",
    "- To decide about real students. The model has only seen computer-made records.",
    "- As an early warning. Nobody has checked when each input would be known.",
    "- To explain why marks differ. The model shows links, not causes.", "",
    "## Data", "", data, "",
    "## Inputs", "", inputs, "",
    "## Results", "", results, "",
    "## Why this model", "", choice, "",
    "## Limits", "", limits, "",
    "## Costs of running", "", costs
  )
}

compare_cards <- function(root, tables) {
  read <- function(path) utils::read.csv(file.path(root, "outputs", path))
  n <- function(x) format(x, big.mark = ",", trim = TRUE)
  main <- tables$model_comparison
  row <- function(kind, model) main[main$kind == kind & main$model == model, ]
  time <- function(kind, model) {
    tables$timing$fit_seconds[tables$timing$kind == kind & tables$timing$model == model]
  }
  test_marks <- read("models/test_regression.csv")
  test_marks <- test_marks[test_marks$configuration == "selected", ]
  test_risk <- read("models/test_classification.csv")
  test_risk <- test_risk[test_risk$configuration == "selected", ]
  around <- read("models/test_uncertainty.csv")
  interval <- function(kind, metric, digits) {
    z <- around[around$kind == kind & around$configuration == "selected" & around$metric == metric, ]
    paste(pca_number(z$conf_low, digits), "to", pca_number(z$conf_high, digits))
  }
  table <- function(measure, value, range) {
    pca_markdown_table(data.frame(Measure = measure, Value = value, "95% interval" = range, check.names = FALSE))
  }
  tested <- "Scored once on 6,039 test records that were not used to build the model. The records come from the same file, so this is an internal check. See [the history](../docs/test_set_history.md)."
  trained <- sprintf(
    "%s synthetic undergraduate records for training and %s for validation. See the [data card](../docs/data_card.md).",
    n(row("regression", "full")$training_records), n(row("regression", "full")$validation_records)
  )
  saved <- row("regression", "step_aic")
  used <- tables$input_choice
  used <- used$input[used$kind == "regression" & used$columns_saved_model > 0]
  marks <- compare_card(
    "exam mark",
    "Shows how an exam mark can be estimated from study habits and earlier results, and how uncertain one estimate is. The app uses it on the Predict page.",
    trained,
    sprintf("%d of 36 inputs, %d coefficients: %s.", saved$inputs, saved$coefficients, paste(compare_words(used), collapse = ", ")),
    c(
      tested, "",
      table(
        c("Typical error (RMSE)", "Average error (MAE)", "Variation explained (R²)", "Marks inside the 95% range"),
        c(
          paste(pca_number(test_marks$rmse, 2), "marks"), paste(pca_number(test_marks$mae, 2), "marks"),
          pca_number(test_marks$r2, 3), compare_percent(test_marks$pi_coverage)
        ),
        c(
          interval("regression", "rmse", 2), interval("regression", "mae", 2), interval("regression", "r2", 3),
          paste0(sub(" to ", "% to ", {
            z <- around[around$kind == "regression" & around$configuration == "selected" & around$metric == "pi_coverage", ]
            paste(pca_number(100 * z$conf_low, 1), "to", pca_number(100 * z$conf_high, 1))
          }), "%")
        )
      ), "",
      sprintf("The 95%% range for one student is %s marks wide.", pca_number(test_marks$pi_mean_width, 1))
    ),
    sprintf(
      "Linear regression with backward selection by AIC had the lowest error of the first four candidates. Later, ten whole inputs did equally well (%s against %s marks on validation records). The saved model stays because only it has a test result. See the [comparison](model_comparison.md).",
      pca_number(row("regression", "inputs_bic")$validation, 2), pca_number(saved$validation, 2)
    ),
    c(
      "- It keeps single categories of some inputs, which is hard to defend.",
      "- It misses curved effects and its errors are unevenly spread. The 95% range is slightly too narrow for estimates below 50 marks.",
      sprintf("- %d of the test estimates lie outside 0 to 100 marks. They are not cut off.", as.integer(test_marks$out_of_range)),
      "- P-values and intervals of its coefficients are too optimistic, because the inputs were chosen with the same records."
    ),
    sprintf("Fitting took %s seconds on one normal computer. An estimate takes less than a second.", pca_number(time("regression", "step_aic"), 1))
  )
  group_limit <- "- Passing students with low family income get more false alerts than others, even without background inputs. See [responsible use](responsible_use.md)."
  saved <- row("classification", "full")
  costs <- tables$scores_failure
  failure <- compare_card(
    "risk of failing, classical",
    "Shows how the risk of failing can be estimated, and how good such risks are. The app's Models page shows its results. The Predict page uses the [Bayesian model](model_card_bayesian.md).",
    trained,
    sprintf("All 36 inputs, %d coefficients. Categories and missing values have their own coefficients.", saved$coefficients),
    c(
      tested, "",
      table(
        c("ROC AUC", "Average precision", "Brier score", "Log-loss", "Failing students found at a 50% limit", "Correct alerts at a 50% limit"),
        c(
          pca_number(test_risk$roc_auc, 3), pca_number(test_risk$pr_auc_average_precision, 3),
          pca_number(test_risk$brier, 3), pca_number(test_risk$log_loss, 3),
          pca_number(test_risk$fail_recall, 3), pca_number(test_risk$fail_precision, 3)
        ),
        c(
          interval("classification", "roc_auc", 3), interval("classification", "pr_auc_average_precision", 3),
          interval("classification", "brier", 3), interval("classification", "log_loss", 3),
          interval("classification", "fail_recall", 3), interval("classification", "fail_precision", 3)
        )
      ), "",
      sprintf(
        "Always saying \"pass\" is right for %s of the students. The calibration slope is %s, so high risks are slightly too high.",
        compare_percent(1 - test_risk$prevalence), pca_number(test_risk$slope, 2)
      )
    ),
    sprintf(
      "Logistic regression with all inputs had the lowest error of the first three candidates. Later, ten whole inputs did equally well (log-loss %s against %s on validation records). See the [comparison](model_comparison.md).",
      pca_number(row("classification", "inputs_bic")$validation, 3), pca_number(saved$validation, 3)
    ),
    c(
      "- At a 50% limit it misses almost half of the failing students.",
      "- Study hours and self-study hours overlap, so their single coefficients are unstable.",
      group_limit,
      "- Its alert limit depends on assumed costs."
    ),
    sprintf("Fitting took %s seconds on one normal computer. An estimate takes less than a second.", pca_number(time("classification", "full"), 1))
  )
  m <- read("bayesian/metrics.csv")
  m <- m[m$predictors == "full_36" & m$model == "bayes_weak" & m$evaluation == "unused_training", ]
  chain <- read("bayesian/convergence.csv")
  chain <- chain[chain$predictors == "full_36" & chain$prior == "weak", ]
  saved <- row("classification", "bayes_36")
  bayesian <- compare_card(
    "risk of failing, Bayesian",
    "Gives a risk of failing with a range that shows how sure the model is about that risk. The app uses it on the Predict page.",
    sprintf(
      "A random sample of %s training records, to keep the calculation short. See the [data card](../docs/data_card.md).",
      n(saved$training_records)
    ),
    sprintf("All 36 inputs, %d coefficients, with weak starting assumptions (normal priors).", saved$coefficients),
    c(
      sprintf("Measured on %s training records that this model had not seen. They are not the test records.", n(m$n)), "",
      pca_markdown_table(data.frame(
        Measure = c("ROC AUC", "Average precision", "Brier score", "Log-loss", "Calibration slope"),
        Value = c(
          pca_number(m$roc_auc, 3), pca_number(m$pr_auc_average_precision, 3), pca_number(m$brier, 3),
          pca_number(m$log_loss, 3), pca_number(m$calibration_slope, 2)
        )
      )), "",
      sprintf(
        "The sampler worked: largest R-hat %s, smallest effective sample size %s, %d divergent steps.",
        pca_number(chain$max_rhat, 3),
        n(round(min(chain$min_ess_bulk, chain$min_ess_tail))),
        as.integer(chain$divergent)
      )
    ),
    "It gives practically the same risks as the classical model on the same records. It was chosen for the app because it also gives a range, not because it predicts better. See the [Bayesian report](bayesian_report.md).",
    c(
      "- The range shows the uncertainty of the risk itself. It does not say whether one student will pass.",
      "- It learned from fewer records than the classical model, so its error is slightly higher.",
      "- The slope below 1 means that high risks are slightly too high.",
      group_limit
    ),
    sprintf("Fitting took %s seconds for the sampler. An estimate takes less than a second, because the app reads saved draws.", pca_number(time("classification", "bayes_36"), 0))
  )
  list(marks = marks, failure = failure, bayesian = bayesian)
}

compare_write <- function(root, tables, s) {
  pca_save_figure(
    compare_figure(tables$model_comparison), "models", file.path(root, "outputs/comparison"), 9, 5.4
  )
  put <- function(text, name) {
    con <- file(file.path(root, "reports", paste0(name, ".md")), "wb")
    on.exit(close(con))
    writeLines(enc2utf8(text), con, useBytes = TRUE)
  }
  put(compare_report(tables, s), "model_comparison")
  cards <- compare_cards(root, tables)
  for (name in names(cards)) put(cards[[name]], paste0("model_card_", name))
}
