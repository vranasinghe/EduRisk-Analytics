# Screens. Every number shown here comes from the exported bundle.
app_num <- function(x, digits = 0) {
  formatC(round(x, digits) + 0, format = "f", digits = digits, big.mark = ",")
} # Adding 0 turns minus zero into zero.

app_pct <- function(x, digits = 0) paste0(app_num(100 * x, digits), "%")
app_change <- function(x) paste0(ifelse(round(100 * x, 1) > 0, "+", ""), app_pct(x, 1))

app_p <- function(p) {
  ifelse(
    is.na(p),
    "not available",
    ifelse(p < .001, "below 0.001", formatC(p, format = "f", digits = 3))
  )
}

APP_SECTIONS <- c(
  main = "Main inputs",
  study = "Study and earlier results",
  wellbeing = "Wellbeing",
  background = "Background and access"
)

APP_FILTERS <- c("exam_difficulty", "gender", "school_type", "family_income", "urban_rural")

APP_FAMILIES <- c(
  "Two-group averages" = "means",
  "Pass rates" = "proportions",
  "Linked categories" = "categorical",
  "Averages over several groups" = "omnibus_means",
  "Two factors together" = "factorial",
  "Two factors, not grouped" = "continuous_sensitivity",
  "Equal spread" = "variance_diagnostics",
  "School and university records" = "cohort_context"
)

app_icon <- function(kind) {
  path <- c(
    alert = "<path d='M12 3.5 21.5 20h-19z'/><path d='M12 10v4.5M12 17.2v.1'/>",
    ok = "<circle cx='12' cy='12' r='9'/><path d='m8 12.3 2.8 2.7L16 9.6'/>",
    info = "<circle cx='12' cy='12' r='9'/><path d='M12 11v5M12 7.7v.1'/>"
  )[[kind]]
  htmltools::HTML(
    sprintf(
      "<svg class='icon' viewBox='0 0 24 24' width='22' height='22' fill='none' stroke='currentColor' stroke-width='1.8' stroke-linecap='round' stroke-linejoin='round' aria-hidden='true'>%s</svg>",
      path
    )
  )
}

app_note <- function(..., kind = "info") {
  htmltools::div(
    class = paste("note", paste0("note-", kind)),
    app_icon(if (kind == "error") "alert" else kind),
    htmltools::div(...)
  )
}

# Menu icons, drawn for this app.
APP_PAGE_ICONS <- c(
  "Overview" = "<path d='M4 11.5 12 5l8 6.5V19H4z'/><path d='M10 19v-5h4v5'/>",
  "Explore" = "<path d='M4 20h16'/><path d='M6.5 20v-6M12 20V6M17.5 20v-9'/>",
  "Tests" = "<path d='M3 18c5 0 5-12 9-12s4 12 9 12'/><path d='M12 6v12'/>",
  "Models" = "<path d='M4 4v16h16'/><path d='m7 15 4-4 3 2 5-6'/>",
  "PCA and Bayes" = "<path d='M12 12 5 19M12 12V3.5M12 12l8 4'/><circle cx='12' cy='12' r='1.6'/>",
  "Predict" = "<circle cx='12' cy='8' r='3.5'/><path d='M5 20c.6-4 3.4-6 7-6s6.4 2 7 6'/>",
  "Costs" = "<path d='M4 7h16M4 12h16M4 17h16'/><circle cx='9' cy='7' r='2'/><circle cx='15' cy='12' r='2'/><circle cx='7' cy='17' r='2'/>",
  "Proposals" = "<path d='M6 3.5h8l4 4V20.5H6z'/><path d='M9 11h6M9 15h6'/>",
  "Limits" = "<path d='M12 3.5 19 6v6c0 4.5-3 7.2-7 8.5-4-1.3-7-4-7-8.5V6z'/><path d='M12 8.5v4M12 15.5v.1'/>"
)

app_page_icon <- function(name) {
  htmltools::HTML(sprintf(
    "<svg class='icon' viewBox='0 0 24 24' width='20' height='20' fill='none' stroke='currentColor' stroke-width='1.7' stroke-linecap='round' stroke-linejoin='round' aria-hidden='true'>%s</svg>",
    APP_PAGE_ICONS[[name]]
  ))
}

# One key figure with its name and where it comes from.
app_metric <- function(label, value, detail) {
  htmltools::div(
    class = "metric",
    htmltools::p(class = "metric-label", label),
    htmltools::p(class = "metric-value", value),
    htmltools::p(class = "metric-detail", detail)
  )
}

app_tag <- function(text) htmltools::span(class = "tag-simulated", text)

app_page <- function(name, title, lead, ..., tag = NULL) {
  bslib::nav_panel(
    name,
    value = name,
    icon = app_page_icon(name),
    htmltools::div(
      class = "page",
      htmltools::h1(title, if (!is.null(tag)) app_tag(tag)),
      htmltools::p(class = "lead-text", lead),
      ...
    )
  )
}

app_section <- function(title, ...) {
  htmltools::tags$section(class = "block", htmltools::h2(title), ...)
}

app_missing <- function(what) {
  app_note(
    kind = "alert",
    htmltools::strong(paste(what, "has not been run.")),
    " Nothing is shown in its place. Run that step and then the dashboard step."
  )
}

# A plain table. Text columns are left aligned and number columns right aligned.
app_table <- function(data, caption, numeric = character(), highlight = NULL) {
  cell <- function(tag, j, x, ...) tag(class = if (names(data)[j] %in% numeric) "num", x, ...)
  htmltools::tagList(
    htmltools::p(class = "table-title", `aria-hidden` = "true", caption),
    htmltools::div(
      class = "table-scroll",
      tabindex = "0",
      role = "region",
      `aria-label` = caption,
      htmltools::tags$table(
        class = "table",
        htmltools::tags$caption(class = "visually-hidden", caption),
        htmltools::tags$thead(htmltools::tags$tr(lapply(seq_along(data), function(j) {
          cell(htmltools::tags$th, j, names(data)[j], scope = "col")
        }))),
        htmltools::tags$tbody(lapply(seq_len(nrow(data)), function(i) {
          htmltools::tags$tr(
            class = if (i %in% highlight) "row-chosen",
            lapply(seq_along(data), function(j) {
              if (j == 1L) {
                cell(htmltools::tags$th, j, data[[j]][i], scope = "row")
              } else {
                cell(htmltools::tags$td, j, data[[j]][i])
              }
            })
          )
        }))
      )
    )
  )
}

app_figure <- function(bundle, path) {
  alt <- bundle$figures$alt[match(path, bundle$figures$path)]
  if (is.na(alt)) return(NULL)
  htmltools::tags$figure(
    htmltools::tags$a(
      href = app_figure_url(path),
      target = "_blank",
      rel = "noopener",
      title = "Open the full-size chart in a new tab",
      htmltools::tags$img(src = app_figure_url(path), alt = alt, loading = "lazy")
    ),
    htmltools::tags$figcaption(alt)
  )
}

app_go <- function(id, text) shiny::actionLink(id, text, class = "go-link")

# One labelled input. Units are part of the label; limits are written below it.
app_input <- function(field) {
  id <- paste0("in_", field$name)
  label <- if (nzchar(field$unit)) {
    htmltools::tagList(field$label, htmltools::span(class = "unit", field$unit))
  } else {
    field$label
  }
  if (field$kind == "choice") {
    return(
      shiny::selectInput(
        id,
        label,
        choices = c(app_choices(field), if (field$optional) c("Not known" = "not_known")),
        selected = field$typical,
        selectize = FALSE,
        width = "100%"
      )
    )
  }
  if (field$kind == "yes_no") {
    return(
      shiny::selectInput(
        id,
        label,
        choices = c("No" = "0", "Yes" = "1"),
        selected = field$typical,
        selectize = FALSE,
        width = "100%"
      )
    )
  }
  help <- paste0(
    if (is.finite(field$maximum)) {
      paste(format(field$minimum), "to", format(field$maximum))
    } else {
      paste(format(field$minimum), "or more")
    },
    if (field$optional) ". Leave empty if not known" else ""
  )
  htmltools::div(
    class = "field",
    shiny::numericInput(
      id,
      label,
      value = as.numeric(field$typical),
      min = field$minimum,
      max = if (is.finite(field$maximum)) field$maximum else NA,
      step = field$step,
      width = "100%"
    ),
    htmltools::div(class = "help", help)
  )
}

# A saved 95% interval of a test result.
app_interval <- function(bundle, kind, metric, digits) {
  u <- bundle$tables$uncertainty
  z <- u[u$kind == kind & u$configuration == "selected" & u$metric == metric, ]
  paste(app_num(z$conf_low, digits), "to", app_num(z$conf_high, digits))
}

app_overview <- function(bundle) {
  s <- bundle$students
  r <- bundle$tables$regression
  k <- bundle$tables$classification
  pick <- function(z) z[z$configuration == "selected", ]
  gain <- bundle$tables$gain_needed
  best <- bundle$tables$primary_policies
  best <- best[best$source == "bayes" & best$policy == "analytic", ]
  finding <- function(title, text, id, link) {
    htmltools::tags$li(htmltools::strong(title), htmltools::span(text), app_go(id, link))
  }
  incomplete <- mean(!stats::complete.cases(s))
  app_page(
    "Overview",
    "Student exam performance",
    "What a set of computer-generated student records shows, and how far its predictions can be trusted.",
    htmltools::div(
      class = "metrics",
      app_metric(
        "Student records", app_num(nrow(s)),
        sprintf("Undergraduates with %d inputs each, all made by a program", nrow(bundle$fields))
      ),
      app_metric(
        "Students who failed", app_pct(mean(s$pass_status == "Fail"), 1),
        sprintf("%s students with fewer than 50 marks", app_num(sum(s$pass_status == "Fail")))
      ),
      app_metric(
        "Exam mark: typical error", paste(app_num(pick(r)$rmse, 2), "marks"),
        sprintf("RMSE on 6,039 test records, 95%% interval %s", app_interval(bundle, "regression", "rmse", 2))
      ),
      app_metric(
        "Failure: ranking score", app_num(pick(k)$roc_auc, 3),
        sprintf(
          "ROC AUC on 6,039 test records, 95%% interval %s",
          app_interval(bundle, "classification", "roc_auc", 3)
        )
      )
    ),
    htmltools::div(
      class = "split split-even",
      app_section(
        "Exam marks",
        htmltools::p(
          sprintf(
            "The average mark is %s, and 50 marks are needed to pass. %s of the records have at least one missing value; no record was removed for that.",
            app_num(mean(s$exam_score), 1),
            app_pct(incomplete)
          )
        ),
        shiny::plotOutput("overview_marks", height = "420px")
      ),
      app_section(
        "Main findings",
        htmltools::tags$ul(
          class = "findings",
          finding(
            "Marks can be estimated, but only roughly.",
            sprintf(
              "On test records the model is off by %s marks on average and explains %s of the variation.",
              app_num(pick(r)$mae, 1),
              app_pct(pick(r)$r2)
            ),
            "go_models",
            "See the models"
          ),
          finding(
            "Failing students can be ranked quite well.",
            sprintf(
              "Given one failing and one passing student, the model gives the failing one the higher risk %s of the time.",
              app_pct(pick(k)$roc_auc)
            ),
            "go_predict",
            "Try an estimate"
          ),
          finding(
            "A lower alert limit costs less only if support works.",
            sprintf(
              "Alerting at a %s risk finds %s of failing students but alerts %s of all students. Support must add about %s marks before this beats a 50%% limit.",
              app_pct(best$cutoff),
              app_pct(best$recall),
              app_pct(best$alert_share),
              app_num(gain$gain_needed[gain$compared_with == "usual"], 1)
            ),
            "go_costs",
            "Change the costs"
          ),
          if (bundle$status$bayesian == "available") {
            finding(
              "Bayesian and classical models agree.",
              "With this many records their predictions are practically the same.",
              "go_bayes",
              "See the Bayesian results"
            )
          },
          if (bundle$status$pca == "available") {
            finding(
              "Principal components do not help.",
              "A few components predict worse than the original inputs.",
              "go_pca",
              "See the PCA results"
            )
          },
          finding(
            "Low-income students get more false alerts.",
            app_group_note(bundle),
            "go_limits",
            "See the limits"
          )
        )
      )
    )
  )
}

app_explore <- function(bundle) {
  f <- bundle$fields
  groups <- lapply(names(APP_SECTIONS), function(k) {
    stats::setNames(f$name[f$section == k], f$label[f$section == k])
  })
  names(groups) <- APP_SECTIONS
  pairs <- app_input_links(bundle)
  label <- function(x) f$label[match(x, f$name)]
  filter <- function(n) {
    x <- app_field(f, n)
    shiny::selectInput(
      paste0("filter_", n),
      x$label,
      c("All" = "all", app_choices(x)),
      selectize = FALSE,
      width = "100%"
    )
  }
  app_page(
    "Explore",
    "Explore the records",
    "Compare groups of students. This page describes the records only: it runs no tests, and a difference here is not a cause.",
    htmltools::div(
      class = "split split-side",
      htmltools::div(
        class = "controls",
        shiny::selectInput(
          "explore_by",
          "Compare by",
          groups,
          selected = "exam_difficulty",
          selectize = FALSE,
          width = "100%"
        ),
        htmltools::h2("Keep only"),
        lapply(APP_FILTERS, filter),
        shiny::actionButton("explore_reset", "Clear filters", class = "btn-outline-primary")
      ),
      htmltools::div(
        htmltools::div(`aria-live` = "polite", shiny::uiOutput("explore_note")),
        app_section(
          "Pass and fail in this selection",
          shiny::uiOutput("explore_split"),
          shiny::plotOutput("explore_marks", height = "270px")
        ),
        app_section(
          "Compare groups",
          htmltools::div(
            class = "toolbar",
            shiny::selectInput(
              "explore_measure",
              "Show",
              c("Share of students who failed" = "failed", "Average exam mark" = "mark"),
              selectize = FALSE,
              width = "300px"
            )
          ),
          shiny::plotOutput("explore_plot", height = "330px"),
          htmltools::p(
            class = "help",
            "Lines show 95% intervals. The dashed line is the value in all records."
          ),
          shiny::uiOutput("explore_table")
        ),
        app_section(
          "Which inputs go with higher marks?",
          shiny::plotOutput("links_plot", height = "480px"),
          htmltools::p(
            class = "help",
            "Correlation of each numeric input with the exam mark in this selection. 0 means no straight-line link, and 1 or -1 a perfect one. A link is not a cause."
          ),
          htmltools::tags$details(
            htmltools::tags$summary("Show as a table"),
            shiny::uiOutput("links_table")
          )
        ),
        app_section(
          "Inputs that overlap",
          htmltools::p(
            "These pairs carry similar information, so their single effects in a model cannot be read alone."
          ),
          app_table(
            data.frame(
              Input = label(pairs$a),
              "Goes with" = label(pairs$b),
              Correlation = app_num(pairs$r, 2),
              check.names = FALSE
            ),
            sprintf("Correlations of at least 0.1 between numeric inputs, all %s records", app_num(nrow(bundle$students))),
            "Correlation"
          )
        )
      )
    )
  )
}

# What each group of tests asks, in plain words.
APP_FAMILY_TEXT <- c(
  means = "Do two groups have different averages? The unit is that of the outcome.",
  proportions = "Do two groups pass equally often?",
  categorical = "Are two categories linked? Cram\u00e9r's V is 0 for no link and 1 for a perfect one.",
  omnibus_means = "Do the averages of several groups differ? Partial eta squared is the share of variation that goes with the groups.",
  factorial = "Do two factors matter together? Partial eta squared is the share of variation that goes with each one.",
  continuous_sensitivity = "The same questions with exact values instead of groups.",
  variance_diagnostics = "Are values spread equally in all groups? This checks an assumption of other tests.",
  cohort_context = "Do school and university records differ? They come from the same program."
)

app_tests_summary <- function(z) {
  paste(
    sprintf("%d of %d results show a clear difference.", sum(z$clear), nrow(z)),
    if (all(z$agree)) {
      "Every check gives the same answer."
    } else {
      sprintf("In %d of them, at least one check gives another answer.", sum(!z$agree))
    }
  )
}

app_tests_page <- function(bundle) {
  app_page(
    "Tests",
    "Statistical tests",
    "Which differences are larger than chance would explain, and how large they are.",
    app_note(
      "These questions were chosen after looking at the data, so the results are exploratory. With 40,248 records even tiny differences can be clear, so read the size as well. \"No clear difference\" does not prove that groups are equal."
    ),
    htmltools::div(
      class = "toolbar",
      shiny::selectInput(
        "test_family",
        "Show",
        c(APP_FAMILIES, "All tests" = "all"),
        selected = "means",
        selectize = FALSE,
        width = "320px"
      )
    ),
    app_section(
      "Result",
      shiny::uiOutput("tests_summary"),
      shiny::conditionalPanel(
        "input.test_family != 'all'",
        shiny::plotOutput("tests_plot", height = "auto")
      ),
      shiny::uiOutput("tests_table")
    ),
    htmltools::p(
      class = "help",
      "p-values are adjusted for the number of tests in each group (Holm). \"Same in every check\" means the result did not change when missing values were filled in, unusual values were left out, or only complete records were used."
    )
  )
}

app_predict <- function(bundle) {
  f <- bundle$fields
  inputs <- function(k) {
    htmltools::div(
      class = "form-grid",
      lapply(which(f$section == k), function(i) app_input(f[i, ]))
    )
  }
  app_page(
    "Predict",
    "Estimate one student's result",
    "Enter a made-up student, never a real one. The app does not save the values. The saved models return a mark, a risk of failing and the inputs that moved the risk most.",
    htmltools::div(
      class = "split split-form",
      htmltools::div(
        class = "form-panel",
        htmltools::div(
          class = "example-row",
          shiny::selectInput(
            "example",
            "Start from",
            c("Typical student", names(bundle$examples)),
            selectize = FALSE,
            width = "100%"
          ),
          shiny::actionButton("load_example", "Fill in", class = "btn-outline-primary")
        ),
        htmltools::h2(APP_SECTIONS[["main"]]),
        inputs("main"),
        htmltools::div(`aria-live` = "assertive", shiny::uiOutput("form_errors")),
        shiny::actionButton("score", "Estimate", class = "btn-primary btn-wide"),
        htmltools::h2("Other inputs"),
        htmltools::p(class = "help", "These matter less and start at typical values."),
        bslib::accordion(
          id = "form_sections",
          open = FALSE,
          multiple = TRUE,
          lapply(names(APP_SECTIONS)[-1], function(k) {
            bslib::accordion_panel(APP_SECTIONS[[k]], value = k, inputs(k))
          })
        )
      ),
      htmltools::div(
        class = "results",
        `aria-live` = "polite",
        shiny::uiOutput("stale"),
        shiny::uiOutput("risk_card"),
        shiny::uiOutput("mark_card"),
        shiny::uiOutput("reasons"),
        htmltools::p(
          class = "help",
          "Do not use this for a real person. The models learned from generated records, nobody has checked when each input would be known, and passing students from low-income families get more false alerts."
        )
      )
    )
  )
}

# Every compared model of one kind, best first.
app_model_table <- function(bundle, kind) {
  z <- bundle$tables$model_comparison
  z <- z[z$kind == kind, ]
  z <- z[order(z$validation), ]
  digits <- if (kind == "regression") 2 else 3
  data.frame(
    Model = z$name,
    Inputs = z$inputs,
    "Error in five folds" = ifelse(is.na(z$cv_mean), "not run", app_num(z$cv_mean, digits)),
    "Validation error" = app_num(z$validation, digits),
    "Change from all 36 inputs" = ifelse(z$model == "full", "", app_change(z$validation_change)),
    Result = ifelse(
      grepl("^bayes", z$model) & z$verdict == "practically similar",
      "Similar to classical*",
      app_capital(z$verdict)
    ),
    check.names = FALSE
  )
}

app_capital <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

# Confusion matrix of the final failure model at a limit of 50%.
app_confusion <- function(k) {
  data.frame(
    Outcome = c("Really failed", "Really passed"),
    "Model says fail" = app_num(c(k$tp, k$fp)),
    "Model says pass" = app_num(c(k$fn, k$tn)),
    check.names = FALSE
  )
}

app_models <- function(bundle) {
  r <- bundle$tables$regression
  k <- bundle$tables$classification
  best <- k[k$configuration == "selected", ]
  name <- c(
    selected = "Final model",
    previous = "Previous mark only",
    mean = "Same mark for everyone",
    majority = "Same risk for everyone"
  )
  compared <- bundle$tables$model_comparison
  loss <- function(model) {
    app_num(compared$validation[compared$kind == "classification" & compared$model == model], 3)
  }
  comparison <- function(kind, title) {
    z <- app_model_table(bundle, kind)
    app_table(z, title, names(z)[2:5], grep("saved model", z$Model, fixed = TRUE))
  }
  marks <- app_section(
    "Results on test records",
    app_table(
      data.frame(
        Model = name[r$configuration],
        "Typical error (RMSE, marks)" = app_num(r$rmse, 2),
        "Average error (MAE, marks)" = app_num(r$mae, 2),
        "Variation explained (R\u00b2)" = app_pct(r$r2, 1),
        "Inside 95% interval" = app_pct(r$pi_coverage, 1),
        check.names = FALSE
      ),
      "Exam mark models on test records",
      c(
        "Typical error (RMSE, marks)", "Average error (MAE, marks)",
        "Variation explained (R\u00b2)", "Inside 95% interval"
      ),
      1
    ),
    htmltools::p(
      class = "help",
      sprintf(
        "Final model, 95%% intervals: RMSE %s marks, R\u00b2 %s.",
        app_interval(bundle, "regression", "rmse", 2),
        app_interval(bundle, "regression", "r2", 3)
      ),
      " Below an estimate of 50 marks, slightly fewer than 95% of the marks fall inside the range."
    )
  )
  failure <- htmltools::tagList(
    app_section(
      "Results on test records",
      app_table(
        data.frame(
          Model = name[k$configuration],
          "Ranking (ROC AUC)" = app_num(k$roc_auc, 3),
          "Average precision" = app_num(k$pr_auc_average_precision, 3),
          "Brier score" = app_num(k$brier, 3),
          "Log-loss" = app_num(k$log_loss, 3),
          "Failing students found at 50%" = app_pct(k$fail_recall, 1),
          check.names = FALSE
        ),
        "Failure risk models on test records",
        c(
          "Ranking (ROC AUC)", "Average precision", "Brier score", "Log-loss",
          "Failing students found at 50%"
        ),
        1
      ),
      htmltools::p(
        class = "help",
        sprintf(
          "Final model, 95%% interval for ROC AUC: %s. For Brier score and log-loss, lower is better.",
          app_interval(bundle, "classification", "roc_auc", 3)
        )
      )
    ),
    app_section(
      "Right and wrong answers at a limit of 50%",
      app_table(
        app_confusion(best),
        "Confusion matrix of the final model: number of test students",
        c("Model says fail", "Model says pass")
      ),
      htmltools::p(
        sprintf(
          "%s of all answers are right. But always saying \"pass\" would be right for %s, and at this limit the model misses %s of the %s failing students. The Costs page shows other limits.",
          app_pct(best$accuracy, 1), app_pct(1 - best$prevalence, 1), app_num(best$fn),
          app_num(best$fn + best$tp)
        )
      )
    ),
    htmltools::div(
      class = "chart-grid",
      app_section("ROC curve", shiny::plotOutput("roc", height = "330px")),
      app_section("Precision and recall", shiny::plotOutput("pr", height = "330px")),
      app_section("Calibration", shiny::plotOutput("calibration", height = "330px"))
    ),
    htmltools::p(
      class = "help",
      "Dashed lines show a model that knows nothing (first two charts) and perfect agreement (last chart). At high estimated risks the model is slightly too sure."
    )
  )
  app_page(
    "Models",
    "How good are the models?",
    sprintf(
      "The final models were scored once on %s test records that were not used to build them.",
      app_num(sum(bundle$tables$reliability$n))
    ),
    app_note(
      sprintf(
        "The test results belong to the classical models. For the risk of failing, the Predict page uses a Bayesian model, because it also gives a range. On the same validation records both are about equally good: log-loss %s and %s.",
        loss("full"), loss("bayes_36")
      )
    ),
    bslib::navset_underline(
      id = "models_tab",
      bslib::nav_panel(
        "Exam mark",
        marks,
        app_section(
          "Errors of single estimates",
          app_figure(bundle, "outputs/models/figures/regression_residuals.png"),
          htmltools::p(
            class = "help",
            "Good errors form an even band around zero. Here the spread changes and a slight curve remains, so intervals for low marks are a little too narrow."
          )
        )
      ),
      bslib::nav_panel("Risk of failing", failure),
      bslib::nav_panel(
        "All models compared",
        app_section(
          "Which model predicts best?",
          htmltools::p(
            "All models were compared on the same 6,036 validation records; no test record was used. Changes below 1% count as practically similar."
          ),
          app_figure(bundle, "outputs/comparison/figures/models.png")
        ),
        app_section(
          "The numbers",
          comparison("regression", "Exam mark: RMSE in marks, lower is better"),
          comparison("classification", "Risk of failing: log-loss, lower is better"),
          htmltools::p(
            class = "help",
            "* Compared with the classical model on the same inputs and the same 10,000 training records. All other models were trained on 28,173 records and compared with all 36 inputs. The saved models stay in use because only they have a test result."
          )
        )
      )
    )
  )
}

# Saved results of four rules on the test records, for costs of 100 and 15.
app_fixed_costs <- function(bundle) {
  z <- bundle$tables$test_policies
  z <- z[z$source == "phase4", ]
  z <- z[match(c("analytic", "default_050", "alert_all", "alert_none"), z$policy), ]
  app_table(
    data.frame(
      Rule = c("13% limit", "50% limit", "Alert everyone", "Alert no one"),
      "Failing students found" = app_pct(z$recall, 1),
      "Alerts that are right" = ifelse(is.na(z$precision), "no alerts", app_pct(z$precision, 1)),
      "Students alerted" = app_pct(z$alert_share, 1),
      "Units per 1,000 students" = app_num(z$cost_per_1000),
      check.names = FALSE
    ),
    sprintf("Classical model, %s test records, costs 100 and 15", app_num(z$students[1])),
    c("Failing students found", "Alerts that are right", "Students alerted", "Units per 1,000 students")
  )
}

app_costs_page <- function(bundle) {
  gain <- bundle$tables$gain_needed
  need <- function(k) app_num(gain$gain_needed[gain$compared_with == k], 1)
  app_page(
    "Costs",
    "When should the model raise an alert?",
    "Change the assumed costs and see which rule would cost least.",
    tag = "SIMULATED ASSUMPTIONS",
    app_note(
      "The costs are invented units, not money, and nothing here is a real saving. ",
      if (is.null(bundle$scenario)) {
        ""
      } else {
        sprintf(
          "The simulator uses %s validation records that the model was not trained on. It is not a test result. The first page uses other records, so its numbers differ slightly.",
          app_num(length(bundle$scenario$risk))
        )
      }
    ),
    if (is.null(bundle$scenario)) {
      app_missing("The Bayesian analysis")
    } else {
      htmltools::div(
        class = "split split-side",
        htmltools::div(
          class = "controls",
          shiny::numericInput(
            "cost_missed",
            "Cost of a missed failure (units)",
            bundle$policy$missed,
            min = 1,
            step = 5,
            width = "100%"
          ),
          shiny::numericInput(
            "cost_false",
            "Cost of a false alert (units)",
            bundle$policy$false,
            min = 1,
            step = 1,
            width = "100%"
          ),
          shiny::numericInput(
            "cost_help",
            "Cost of support for every alert (units)",
            0,
            min = 0,
            step = 1,
            width = "100%"
          ),
          htmltools::div(class = "help", "Charged for every alerted student, also when the alert is right."),
          shiny::numericInput(
            "works",
            "Alerted failing students who then pass (%)",
            100,
            min = 1,
            max = 100,
            step = 5,
            width = "100%"
          ),
          htmltools::div(class = "help", "100% means support always works. That is optimistic."),
          shiny::numericInput(
            "capacity",
            "Most students you can alert (%)",
            100,
            min = 1,
            max = 100,
            step = 5,
            width = "100%"
          ),
          shiny::selectInput(
            "rule",
            "Alert limit",
            c("Worked out from the costs" = "formula", "Set it myself" = "own"),
            selectize = FALSE,
            width = "100%"
          ),
          shiny::conditionalPanel(
            "input.rule == 'own'",
            shiny::sliderInput(
              "own",
              "Alert when the risk is at least (%)",
              1,
              99,
              13,
              step = 1,
              width = "100%"
            )
          ),
          shiny::actionButton("cost_reset", "Reset", class = "btn-outline-primary")
        ),
        htmltools::div(
          shiny::uiOutput("cost_metrics"),
          htmltools::div(`aria-live` = "polite", shiny::uiOutput("cost_summary")),
          app_section(
            "Compare the rules",
            shiny::uiOutput("cost_table"),
            shiny::uiOutput("cost_matrix")
          ),
          app_section(
            "Students found and alerted at every limit",
            shiny::plotOutput("reach_plot", height = "360px")
          ),
          app_section("Cost at every alert limit", shiny::plotOutput("cost_plot", height = "340px")),
          app_section(
            "Test results, fixed",
            app_fixed_costs(bundle),
            htmltools::p(
              class = "help",
              "These numbers do not change with the controls. They belong to the classical model; the controls use the Bayesian one, which has no test result. The test records were scored a second time for these rules, so this is not a fresh test."
            )
          ),
          app_section(
            "What this page can tell you",
            htmltools::tags$ul(
              htmltools::tags$li(
                htmltools::strong("Estimated risk"), " comes from the model. It does not change on this page."
              ),
              htmltools::tags$li(
                htmltools::strong("The alert limit"), " follows from the costs you assume, not from the model."
              ),
              htmltools::tags$li(
                htmltools::strong("The support policy"), " is up to people: who reviews an alert and what help is offered."
              ),
              htmltools::tags$li(
                htmltools::strong("The real effect"), " is unknown. A lower simulated cost is not proven savings."
              )
            )
          ),
          app_section(
            "What support would have to achieve",
            htmltools::p(
              sprintf(
                "If support adds the same number of marks to everyone alerted, the 13%% limit costs less than a 50%% limit only when it adds at least %s marks. It costs less than no alerts at all only from %s marks. No trial has measured what support adds.",
                need("usual"),
                need("none")
              )
            )
          )
        )
      )
    }
  )
}

app_methods <- function(bundle) {
  pca <- if (bundle$status$pca != "available") {
    app_missing("The PCA comparison")
  } else {
    z <- bundle$tables$pca_comparison
    variant <- c(
      original = "Original inputs",
      pca_2 = "2 components",
      pca_5 = "5 components",
      pca_80 = "Components for 80% of variance",
      pca_95 = "Components for 95% of variance",
      pca_all = "All components"
    )
    v <- bundle$tables$pca_variance
    kept <- v[v$feature_set == "primary_11" & v$component == 5, ]
    show <- function(kind, digits, unit) {
      a <- z[z$feature_set == "primary_11" & z$kind == kind, ]
      data.frame(
        Inputs = variant[a$variant],
        Components = ifelse(is.na(a$components), "none", a$components),
        Error = app_num(a$validation, digits),
        Change = ifelse(a$variant == "original", "", app_change(a$validation_change)),
        Result = sub("comparator", "comparison model", a$verdict),
        check.names = FALSE
      )
    }
    htmltools::tagList(
      htmltools::p(
        sprintf(
          "Principal components replace related inputs with fewer combined ones. Here they save little: the first five components hold only %s%% of the variance in 11 inputs.",
          app_num(kept$cumulative_percent, 1)
        )
      ),
      app_section(
        "Error with components instead of inputs",
        app_table(
          show("regression", 2),
          "Exam mark, validation RMSE in marks, 11 inputs",
          c("Components", "Error", "Change")
        ),
        app_table(
          show("classification", 4),
          "Risk of failing, validation log-loss, 11 inputs",
          c("Components", "Error", "Change")
        )
      ),
      htmltools::div(
        class = "figure-grid",
        app_figure(bundle, "outputs/pca/figures/scree.png"),
        app_figure(bundle, "outputs/pca/figures/loadings.png"),
        app_figure(bundle, "outputs/pca/figures/biplot.png"),
        app_figure(bundle, "outputs/pca/figures/comparison.png")
      )
    )
  }
  bayes <- if (bundle$status$bayesian != "available") {
    app_missing("The Bayesian analysis")
  } else {
    m <- bundle$tables$bayes_metrics
    m <- m[m$predictors == "full_36" & m$evaluation == "unused_training", ]
    name <- c(
      glm_matched = "Classical, same records",
      bayes_weak = "Bayesian, main prior",
      bayes_tight = "Bayesian, tight prior",
      bayes_wide = "Bayesian, wide prior"
    )
    g <- bundle$tables$bayes_convergence
    g <- g[g$predictors == "full_36", ]
    htmltools::tagList(
      htmltools::p(
        "The Bayesian model gives a range of plausible risks for each student instead of one number. The Predict page uses it."
      ),
      app_section(
        "How strong is each link, and how sure is the model?",
        app_figure(bundle, "outputs/bayesian/figures/posterior.png"),
        htmltools::p(
          class = "help",
          "This chart comes from the smaller model with four inputs. The further a curve is from zero, the stronger the link."
        )
      ),
      app_section(
        "The range of risks for three students",
        app_figure(bundle, "outputs/bayesian/figures/student_risk.png")
      ),
      app_section(
        "Compared with the classical model",
        app_table(
          data.frame(
            Model = name[m$model],
            "Log-loss" = app_num(m$log_loss, 4),
            "Brier score" = app_num(m$brier, 4),
            "ROC AUC" = app_num(m$roc_auc, 4),
            check.names = FALSE
          ),
          sprintf("36 inputs, %s training records not used for fitting", app_num(m$n[1])),
          c("Log-loss", "Brier score", "ROC AUC")
        ),
        htmltools::p(class = "help", "The differences are too small to matter in practice.")
      ),
      app_section(
        "Did the calculation settle?",
        app_table(
          data.frame(
            Prior = c(weak = "Main", tight = "Tight", wide = "Wide")[g$prior],
            "Largest R-hat" = app_num(g$max_rhat, 4),
            "Smallest effective sample" = app_num(pmin(g$min_ess_bulk, g$min_ess_tail)),
            "Divergent steps" = g$divergent,
            Check = ifelse(g$passed, "Passed", "Failed"),
            check.names = FALSE
          ),
          "Convergence checks, 36 inputs",
          c("Largest R-hat", "Smallest effective sample", "Divergent steps")
        ),
        htmltools::p(
          class = "help",
          "R-hat close to 1 and no divergent steps mean that the four chains agree."
        )
      ),
      htmltools::div(
        class = "figure-grid",
        app_figure(bundle, "outputs/bayesian/figures/posterior_predictive.png"),
        app_figure(bundle, "outputs/bayesian/figures/small_samples.png")
      )
    )
  }
  app_page(
    "PCA and Bayes",
    "PCA and Bayesian results",
    "Two other ways to analyse the same records.",
    bslib::navset_underline(
      id = "methods_tab",
      bslib::nav_panel("PCA", pca),
      bslib::nav_panel("Bayesian", bayes)
    )
  )
}

app_proposals <- function(bundle) {
  t <- bundle$tables$trial
  z <- bundle$tables$sample_sizes
  z <- z[z$effect == t$effect & z$power == t$power, ]
  design <- c(
    crd = "Simple random groups",
    rcbd = "Random groups within blocks",
    ancova = "Blocks and previous mark (proposed)",
    ancova_difficulty = "Blocks, previous mark and exam difficulty"
  )
  w <- bundle$tables$weekly_warning
  gain <- range(w$gain[w$version == "weekly"])
  d <- bundle$tables$trend_flags
  flag <- function(decline) {
    d$flagged[d$rule == "strict" & d$noise_sd == 2 & d$decline == decline & d$week == 7]
  }
  trial <- htmltools::tagList(
    app_note(
      htmltools::strong("Proposal only. No trial has been run."),
      " Sample sizes come from synthetic records and must be worked out again with real ones."
    ),
    app_section(
      "The plan",
      htmltools::p(
        sprintf(
          "Randomise %s students to support now or support later, balanced by previous mark. Compare their marks at the week 8 exam, before the second group gets support. With %s marks recorded, the trial has an %s chance of finding a true gain of %s marks.",
          app_num(t$randomised),
          app_num(t$analysed),
          app_pct(t$power),
          t$effect
        )
      ),
      app_table(
        data.frame(
          Design = design[z$design],
          "Marks needed" = app_num(z$analysed),
          "Students to randomise" = app_num(z$randomised),
          "Students to invite" = app_num(z$invited),
          check.names = FALSE
        ),
        sprintf(
          "Students needed to find a gain of %s marks with %s power",
          t$effect,
          app_pct(t$power)
        ),
        c("Marks needed", "Students to randomise", "Students to invite"),
        which(z$design == t$design)
      ),
      htmltools::p(
        class = "help",
        "The last design needs fewer students, but it only helps if the trial covers courses with exams of different difficulty."
      )
    ),
    htmltools::div(
      class = "figure-grid",
      app_figure(bundle, "outputs/experiment/figures/trial_plan.png"),
      app_figure(bundle, "outputs/experiment/figures/power_by_design.png"),
      app_figure(bundle, "outputs/experiment/figures/gain_needed.png")
    )
  )
  weekly <- htmltools::tagList(
    app_note(
      htmltools::strong(
        "Proposal only. Every weekly record here is SIMULATED with invented settings."
      ),
      " The project data hold one record per student and no dates, so they cannot show change over time."
    ),
    app_section(
      "What weekly records could add",
      htmltools::p(
        sprintf(
          "In simulated semesters, weekly study hours and attendance raised the ranking score (AUC) by %s to %s compared with the previous mark alone. A careful rule flagged %s of students who lost half an hour of study each week by week 7, and %s of those who lost a full hour. These figures describe the simulation, not students.",
          app_num(gain[1], 2),
          app_num(gain[2], 2),
          app_pct(flag(.5)),
          app_pct(flag(1))
        )
      )
    ),
    htmltools::div(
      class = "figure-grid",
      app_figure(bundle, "outputs/timeseries/figures/early_warning_by_week.png"),
      app_figure(bundle, "outputs/timeseries/figures/trend_flags.png"),
      app_figure(bundle, "outputs/timeseries/figures/demand_forecast.png")
    )
  )
  app_page(
    "Proposals",
    "Proposals for later work",
    "Plans, not findings. Neither has been carried out.",
    tag = "PROPOSAL",
    bslib::navset_underline(
      id = "proposals_tab",
      bslib::nav_panel("Support trial", trial),
      bslib::nav_panel("Weekly data", weekly)
    )
  )
}

# One sentence on the clearest gap between groups, with its numbers from the saved table.
app_group_note <- function(bundle) {
  z <- bundle$tables$group_rates
  z <- z[z$records == "validation" & z$input == "family_income", ]
  rate <- function(group) app_pct(z$false_alerts[z$group == group])
  sprintf(
    "The model does not treat all groups alike: %s of passing students with low family income get a false alert, against %s with high income. Leaving out background information does not change this.",
    rate("Low"), rate("High")
  )
}

# Mistakes of the model in every group of one characteristic, on the validation records.
app_group_errors <- function(bundle, input) {
  z <- bundle$tables$group_rates
  z <- z[z$records == "validation" & z$input == input, ]
  order_known <- if (input == "family_income") app_choices(app_field(bundle$fields, input)) else z$group
  z <- z[order(match(z$group, order_known)), ]
  show <- function(value, low, high) {
    ifelse(
      z$enough,
      sprintf("%s (%s to %s)", app_pct(value, 1), app_pct(low, 1), app_pct(high, 1)),
      "too few"
    )
  }
  data.frame(
    Group = z$group,
    Students = app_num(z$students),
    "Really fail" = ifelse(z$enough, app_pct(z$failing_share, 1), "too few"),
    "False alerts" = show(z$false_alerts, z$false_low, z$false_high),
    "Missed failures" = show(z$missed, z$missed_low, z$missed_high),
    check.names = FALSE
  )
}

app_limits <- function(bundle) {
  card <- function(...) {
    x <- list(...)
    htmltools::tags$dl(class = "card-list", lapply(names(x), function(n) {
      htmltools::tagList(htmltools::tags$dt(n), htmltools::tags$dd(x[[n]]))
    }))
  }
  points <- function(..., ordered = FALSE) {
    tag <- if (ordered) htmltools::tags$ol else htmltools::tags$ul
    tag(lapply(list(...), htmltools::tags$li))
  }
  checked <- unique(bundle$tables$group_rates$input)
  names(checked) <- bundle$fields$label[match(checked, bundle$fields$name)]
  app_page(
    "Limits",
    "Limits and responsible use",
    "What this project can show, what it cannot, and what must happen before anyone uses it for real students.",
    htmltools::div(
      class = "split split-even",
      app_section(
        "Where the data come from",
        htmltools::p(
          "The file holds 100,000 records made by a computer program for teaching. No real student is described. This app uses the 40,248 undergraduate records."
        ),
        htmltools::p(
          "The program built the links between inputs and marks, so the results say how the program works, not how students learn. The records have ages from 14 to 20, which would be unusual at a real university."
        )
      ),
      app_section(
        "What the results cannot show",
        points(
          "Good results here do not show that the models would work for real students.",
          "Links between inputs and marks are associations. Changing an input would not have to change a mark.",
          "Nobody has checked when each input would be known, so this is not a tested early-warning system.",
          "All records were explored before the models were built, so the test is internal, not independent."
        )
      )
    ),
    app_section(
      "Mistakes by group",
      htmltools::p(app_group_note(bundle)),
      htmltools::div(
        class = "toolbar",
        shiny::selectInput(
          "group_input", "Compare", checked,
          selected = "family_income", selectize = FALSE, width = "320px"
        )
      ),
      shiny::uiOutput("group_table"),
      htmltools::p(
        class = "help",
        "False alerts: share of passing students with an alert. Missed failures: share of failing students without one. Brackets hold 95% intervals. \"Too few\" means fewer than 100 failing or 100 passing students. This check does not show that the model is fair."
      ),
      htmltools::div(
        class = "figure-grid",
        app_figure(bundle, "outputs/groups/figures/income.png"),
        app_figure(bundle, "outputs/groups/figures/gaps.png")
      )
    ),
    htmltools::div(
      class = "split split-even",
      app_section(
        "Right and wrong uses",
        points(
          "Right: teaching, research and discussion about how such models work.",
          "Possible later, after the steps on this page: help a trained person decide whom to offer support.",
          "Never: punish, grade, rank, reject or exclude a student, or decide without a person."
        )
      ),
      app_section(
        "Before any real use",
        htmltools::p(htmltools::strong("None of these steps has been done.")),
        points(
          ordered = TRUE,
          "Get approval from the ethics committee and the data protection officer, and inform students.",
          "Fix the day of the prediction and use only values known by then.",
          "Collect real records from several courses and years, including students who leave.",
          "Fit the models again and test them once on later terms and at another university.",
          "Compare mistakes between groups against a limit that people set first.",
          sprintf(
            "Test the support itself in a randomised trial with about %s students.",
            app_num(bundle$tables$trial$randomised)
          ),
          "Start small, with human review, complaints and a way to switch the system off."
        )
      )
    ),
    app_section(
      "Models in this app",
      card(
        "Exam mark" = "Linear regression with inputs chosen by AIC, built on 28,173 records. The 95% range is a prediction interval.",
        "Risk of failing" = "Bayesian logistic regression with 36 inputs, built on 10,000 records. The 95% range is a credible interval.",
        "Alert limit" = sprintf(
          "%s, from assumed costs of %s for a missed failure and %s for a false alert.",
          app_pct(bundle$policy$cutoff, 1),
          bundle$policy$missed,
          bundle$policy$false
        ),
        "Version" = shiny::uiOutput("version", inline = TRUE)
      )
    ),
    app_section(
      "Data and credit",
      htmltools::p(
        "Data: \"Student Exam Performance & Success Dataset\" by Mobeen Fatima, licence CC BY-NC-SA 4.0. ",
        "Source: kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset. ",
        "Licence text: creativecommons.org/licenses/by-nc-sa/4.0."
      ),
      htmltools::p(
        "Changed here: only undergraduate records are used, student numbers and five other columns are left out, ",
        "and models, tables and charts were added. The author of the data has not reviewed this work."
      )
    ),
    app_section(
      "Reports",
      htmltools::div(
        class = "toolbar",
        shiny::selectInput(
          "report",
          "Report",
          stats::setNames(bundle$reports$path, bundle$reports$title),
          selectize = FALSE,
          width = "320px"
        ),
        shiny::downloadButton("report_file", "Download", class = "btn-outline-primary")
      ),
      htmltools::div(class = "report", shiny::uiOutput("report_text"))
    )
  )
}

app_bootstrap <- function() {
  bslib::bs_theme(
    version = 5,
    bg = "#ffffff",
    fg = "#191919",
    primary = "#1a62b5",
    base_font = bslib::font_collection(
      "Segoe UI", "system-ui", "-apple-system", "Helvetica Neue", "Arial", "sans-serif"
    ),
    "font-size-base" = "1rem",
    "headings-font-weight" = 600,
    "border-radius" = "6px"
  )
}

# Shown instead of the app when its data file cannot be used.
app_problem <- function(message) {
  bslib::page_fluid(
    title = "EduRisk Analytics",
    lang = "en",
    theme = app_bootstrap(),
    htmltools::tags$head(htmltools::tags$link(rel = "stylesheet", href = "app.css")),
    htmltools::div(
      class = "page",
      htmltools::h1("The dashboard cannot start"),
      app_note(kind = "error", message)
    )
  )
}

app_ui <- function(bundle) {
  bslib::page_navbar(
    id = "nav",
    title = htmltools::tagList(
      "EduRisk Analytics",
      htmltools::span(class = "brand-note", "Synthetic exam data")
    ),
    window_title = "EduRisk Analytics (synthetic data)",
    lang = "en",
    fillable = FALSE,
    theme = app_bootstrap(),
    header = htmltools::tagList(
      htmltools::tags$head(
        htmltools::tags$link(rel = "icon", href = "icon.svg", type = "image/svg+xml"),
        htmltools::tags$link(rel = "stylesheet", href = "app.css"),
        htmltools::tags$script(src = "app.js", defer = NA)
      ),
      shiny::useBusyIndicators(),
      htmltools::div(
        class = "synthetic-strip",
        role = "note",
        htmltools::strong("Synthetic data."),
        " These students were made by a computer program. Do not use the results to decide about real people."
      )
    ),
    app_overview(bundle),
    app_explore(bundle),
    app_tests_page(bundle),
    app_models(bundle),
    app_methods(bundle),
    app_predict(bundle),
    app_costs_page(bundle),
    app_proposals(bundle),
    app_limits(bundle)
  )
}
