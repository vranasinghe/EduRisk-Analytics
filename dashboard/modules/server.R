# Behaviour of the app. Saved models are applied to new inputs; nothing is fitted.

# Between model values and form values: "Not known" and Yes/No are text in the form.
app_inputs <- function(values, fields) {
  stats::setNames(
    lapply(seq_len(nrow(fields)), function(i) {
      x <- values[[fields$name[i]]]
      switch(fields$kind[i], choice = if (is.na(x)) "not_known" else x, yes_no = as.character(x), x)
    }),
    paste0("in_", fields$name)
  )
}

app_values <- function(input, fields) {
  stats::setNames(
    lapply(seq_len(nrow(fields)), function(i) {
      x <- input[[paste0("in_", fields$name[i])]]
      if (is.null(x)) return(NULL)
      switch(
        fields$kind[i],
        choice = if (identical(x, "not_known")) NA else x,
        yes_no = suppressWarnings(as.numeric(x)),
        x
      )
    }),
    fields$name
  )
}

# A 0 to 100 scale with the interval, the estimate and one reference tick. The same facts are in
# the text beside it.
app_scale <- function(estimate, low, high, tick, tick_label) {
  at <- function(x) sprintf("%.1f%%", min(max(x, 0), 100))
  htmltools::div(
    class = "scale",
    `aria-hidden` = "true",
    htmltools::div(
      class = "scale-track",
      htmltools::div(
        class = "scale-range",
        style = sprintf("left:%s;width:%.1f%%", at(low), min(high, 100) - max(low, 0))
      ),
      htmltools::div(class = "scale-tick", style = paste0("left:", at(tick))),
      htmltools::div(class = "scale-point", style = paste0("left:", at(estimate)))
    ),
    htmltools::div(
      class = "scale-labels",
      htmltools::span("0"),
      htmltools::span(class = "scale-tick-label", style = paste0("left:", at(tick)), tick_label),
      htmltools::span("100")
    )
  )
}

app_bounded <- function(x) min(max(x, 0), 100)

app_risk_card <- function(z, bundle) {
  if (is.null(bundle$risk)) return(app_missing("The Bayesian analysis"))
  d <- app_decide(z$risk, bundle)
  r <- z$risk
  band <- app_nearby(r$risk, bundle)
  htmltools::tags$section(
    class = "result",
    htmltools::h2("Risk of failing"),
    htmltools::p(class = "value", app_pct(r$risk, 1)),
    htmltools::p(
      sprintf(
        "95%% credible interval: %s to %s. The classical model says %s.",
        app_pct(r$low, 1),
        app_pct(r$high, 1),
        app_pct(z$classical, 1)
      )
    ),
    app_scale(
      100 * r$risk,
      100 * r$low,
      100 * r$high,
      100 * bundle$policy$cutoff,
      sprintf("alert limit %s", app_pct(bundle$policy$cutoff))
    ),
    app_note(
      kind = if (d$alert) "alert" else "ok",
      htmltools::strong(paste0(d$title, ".")),
      " ",
      d$text
    ),
    htmltools::p(
      class = "help",
      sprintf(
        "How reliable is this? Of %s other synthetic students with an estimated risk from %s to %s, %s failed.",
        app_num(band$students),
        app_pct(band$from),
        app_pct(band$to),
        app_pct(band$observed, 1)
      )
    )
  )
}

app_mark_card <- function(z) {
  m <- z$mark
  htmltools::tags$section(
    class = "result",
    htmltools::h2("Exam mark"),
    htmltools::p(
      class = "value",
      app_num(app_bounded(m$estimate), 1),
      htmltools::span(class = "value-unit", "marks")
    ),
    htmltools::p(
      sprintf(
        "95%% prediction interval: %s to %s marks. Single results vary a lot, so the range is wide.",
        app_num(app_bounded(m$low), 1),
        app_num(app_bounded(m$high), 1)
      )
    ),
    app_scale(m$estimate, m$low, m$high, 50, "pass mark 50"),
    if (m$unusual) {
      app_note(
        kind = "alert",
        "This mix of inputs is unlike any training record, so the estimate is a guess outside the data."
      )
    }
  )
}

app_reasons_card <- function(z, fields, show = 8L) {
  r <- z$reasons
  if (is.null(r)) return(NULL)
  shown <- function(n) {
    x <- z$values[[n]]
    k <- app_field(fields, n)
    if (is.na(x)) {
      "not known"
    } else if (k$kind == "yes_no") {
      c("No", "Yes")[x + 1]
    } else {
      trimws(
        paste(
          format(x),
          if (k$unit %in%
              c("%", "marks", "days", "tests", "years", "hours", "hours a day", "hours a night")) {
            k$unit
          } else {
            ""
          }
        )
      )
    }
  }
  top <- max(abs(r$contribution))
  row <- function(i) {
    v <- r$contribution[i]
    up <- v > 0
    htmltools::tags$tr(
      htmltools::tags$th(scope = "row", r$label[i]),
      htmltools::tags$td(shown(r$name[i])),
      htmltools::tags$td(
        if (abs(v) < .005) "No change" else if (up) "Higher risk" else "Lower risk"
      ),
      htmltools::tags$td(
        class = "bar-cell",
        htmltools::div(
          class = "bar",
          `aria-hidden` = "true",
          htmltools::div(
            class = if (up) "bar-up" else "bar-down",
            style = sprintf("width:%.1f%%", 50 * abs(v) / top)
          )
        ),
        htmltools::span(class = "visually-hidden", sprintf("%+.2f", v))
      )
    )
  }
  htmltools::tags$section(
    class = "result",
    htmltools::h2("What moved the risk most"),
    htmltools::p(
      "Compared with an average student in the training records. These are links in the model, not causes."
    ),
    htmltools::div(
      class = "table-scroll",
      htmltools::tags$table(
        class = "table reasons",
        htmltools::tags$thead(
          htmltools::tags$tr(lapply(c("Input", "Value", "Direction", "Size"), function(h) {
            htmltools::tags$th(scope = "col", h)
          }))
        ),
        htmltools::tags$tbody(lapply(seq_len(show), row))
      )
    )
  )
}

app_server <- function(bundle, root = NULL) {
  function(input, output, session) {
    fields <- bundle$fields
    go <- function(id, page, tabset = NULL, tab = NULL) {
      shiny::observeEvent(input[[id]], {
        bslib::nav_select("nav", page)
        if (!is.null(tab)) bslib::nav_select(tabset, tab)
      })
    }
    go("go_models", "Models")
    go("go_predict", "Predict")
    go("go_costs", "Costs")
    go("go_bayes", "PCA and Bayes", "methods_tab", "Bayesian")
    go("go_pca", "PCA and Bayes", "methods_tab", "PCA")
    go("go_limits", "Limits")
    output$overview_marks <- shiny::renderPlot(
      app_plot_marks(bundle$students),
      res = 96,
      alt = "Histogram of exam marks. Most students score between 45 and 80. All marks below 50 are fails."
    )

    # Explore
    selection <- shiny::reactive({
      chosen <- stats::setNames(
        lapply(APP_FILTERS, function(n) input[[paste0("filter_", n)]]),
        APP_FILTERS
      )
      app_filter(bundle$students, Filter(function(x) !is.null(x) && x != "all", chosen))
    })
    groups <- shiny::reactive({
      shiny::req(input$explore_by)
      app_groups(selection(), input$explore_by, fields)
    })
    shiny::observeEvent(
      input$explore_reset,
      for (n in APP_FILTERS) {
        shiny::updateSelectInput(session, paste0("filter_", n), selected = "all")
      }
    )
    output$explore_note <- shiny::renderUI({
      n <- nrow(selection())
      if (!n) {
        return(app_note(kind = "alert", "No record matches these filters. Clear one of them."))
      }
      small <- any(groups()$n < 100)
      htmltools::p(
        class = "count",
        sprintf("%s of %s records selected.", app_num(n), app_num(nrow(bundle$students))),
        if (small) " Some groups have fewer than 100 records, so their shares are uncertain."
      )
    })
    output$explore_plot <- shiny::renderPlot(
      {
        g <- groups()
        shiny::req(g)
        if (identical(input$explore_measure, "mark")) {
          app_plot_groups(g, mean(bundle$students$exam_score), "mark")
        } else {
          app_plot_groups(g, mean(bundle$students$pass_status == "Fail"))
        }
      },
      res = 96,
      alt = shiny::reactive({
        g <- groups()
        if (is.null(g)) {
          "No records selected"
        } else if (identical(input$explore_measure, "mark")) {
          paste("Average mark by group:", paste(g$group, app_num(g$mean_mark, 1), collapse = ", "))
        } else {
          paste(
            "Share failing by group:",
            paste(g$group, app_pct(g$failed / g$n, 1), collapse = ", ")
          )
        }
      })
    )
    output$explore_split <- shiny::renderUI({
      d <- selection()
      shiny::req(nrow(d) > 0)
      failed <- sum(d$pass_status == "Fail")
      share <- failed / nrow(d)
      htmltools::div(
        class = "result-split",
        htmltools::div(
          class = "result-bar",
          `aria-hidden` = "true",
          htmltools::div(class = "result-fail", style = sprintf("width:%.1f%%", 100 * share)),
          htmltools::div(class = "result-pass", style = sprintf("width:%.1f%%", 100 * (1 - share)))
        ),
        htmltools::p(
          sprintf(
            "%s failed (%s students) and %s passed (%s students).",
            app_pct(share, 1), app_num(failed), app_pct(1 - share, 1), app_num(nrow(d) - failed)
          )
        )
      )
    })
    links <- shiny::reactive(app_links(selection(), fields))
    output$links_plot <- shiny::renderPlot(
      {
        shiny::req(links())
        app_plot_links(links())
      },
      res = 96,
      alt = shiny::reactive({
        z <- links()
        if (is.null(z)) {
          "Too few records for correlations"
        } else {
          paste(
            "Strongest correlations with the exam mark:",
            paste(utils::head(z$label, 5), app_num(utils::head(z$r, 5), 2), collapse = ", ")
          )
        }
      })
    )
    output$links_table <- shiny::renderUI({
      z <- links()
      if (is.null(z)) return(htmltools::p("Too few records for correlations."))
      app_table(
        data.frame(Input = z$label, Correlation = app_num(z$r, 2), Records = app_num(z$n)),
        "Correlation with the exam mark",
        c("Correlation", "Records")
      )
    })
    output$explore_marks <- shiny::renderPlot(
      {
        shiny::req(nrow(selection()) > 0)
        app_plot_marks(selection())
      },
      res = 96,
      alt = "Histogram of exam marks for the selected records, split into pass and fail"
    )
    output$explore_table <- shiny::renderUI({
      g <- groups()
      if (is.null(g)) return(NULL)
      by <- app_field(fields, input$explore_by)$label
      app_table(
        stats::setNames(
          data.frame(
            g$group,
            app_num(g$n),
            app_num(g$mean_mark, 1),
            app_pct(g$failed / g$n, 1),
            paste(app_pct(g$low, 1), "to", app_pct(g$high, 1))
          ),
          c(by, "Students", "Average mark", "Failed", "95% interval")
        ),
        paste("Results by", tolower(by)),
        c("Students", "Average mark", "Failed", "95% interval")
      )
    })

    # Tests
    tested <- shiny::reactive({
      shiny::req(input$test_family)
      z <- bundle$tests
      if (input$test_family == "all") z else z[z$family == input$test_family, ]
    })
    output$tests_summary <- shiny::renderUI({
      about <- if (input$test_family != "all") APP_FAMILY_TEXT[[input$test_family]]
      htmltools::p(about, htmltools::strong(app_tests_summary(tested())))
    })
    narrow <- shiny::reactive(isTRUE(session$clientData$output_tests_plot_width < 480))
    output$tests_plot <- shiny::renderPlot(
      {
        shiny::req(input$test_family != "all")
        app_plot_effects(tested(), narrow())
      },
      height = function() app_effects_height(tested(), narrow()),
      res = 96,
      alt = shiny::reactive({
        z <- tested()
        paste("Size of each difference with its 95% interval.", app_tests_summary(z), "The table lists all values.")
      })
    )
    output$tests_table <- shiny::renderUI({
      z <- tested()
      digits <- ifelse(z$effect_label == "Partial eta squared", 4, 3)
      size <- mapply(
        function(e, l, h, d) {
          if (is.na(l)) {
            app_num(e, d)
          } else {
            sprintf("%s (%s to %s)", app_num(e, d), app_num(l, d), app_num(h, d))
          }
        },
        z$effect,
        z$low,
        z$high,
        digits
      )
      measure <- APP_MEASURES[z$effect_label]
      app_table(
        data.frame(
          Outcome = z$outcome,
          "Compared by" = z$topic,
          Measure = unname(measure),
          "Size (95% interval)" = size,
          "Adjusted p" = app_p(z$p_adjusted),
          Result = ifelse(z$clear, "Clear difference", "No clear difference"),
          "Same in every check" = ifelse(z$agree, "Yes", "No"),
          check.names = FALSE
        ),
        sprintf("%d tests, %d with a clear difference", nrow(z), sum(z$clear)),
        c("Size (95% interval)", "Adjusted p"),
        which(z$clear)
      )
    })

    # Predict
    fill <- function(values) {
      x <- app_inputs(values, fields)
      for (i in seq_len(nrow(fields))) {
        id <- paste0("in_", fields$name[i])
        if (fields$kind[i] %in% c("choice", "yes_no")) {
          shiny::updateSelectInput(session, id, selected = x[[id]])
        } else {
          shiny::updateNumericInput(session, id, value = x[[id]])
        }
      }
    }
    shiny::observeEvent(
      input$load_example,
      fill(
        if (input$example %in% names(bundle$examples)) {
          bundle$examples[[input$example]]
        } else {
          app_typical(bundle)
        }
      )
    )
    current <- shiny::reactive(app_values(input, fields))
    scored <- shiny::eventReactive(input$score, {
      values <- current()
      errors <- app_check(values, fields)
      if (length(errors)) return(list(values = values, errors = errors))
      d <- app_record(values, fields)
      list(
        values = values,
        errors = errors,
        mark = app_score_mark(d, bundle),
        risk = app_score_risk(d, bundle),
        classical = app_score_classical(d, bundle),
        reasons = app_reasons(d, bundle)
      )
    })
    shiny::observeEvent(scored(), {
      hidden <- setdiff(fields$section[fields$name %in% names(scored()$errors)], "main")
      if (length(hidden)) bslib::accordion_panel_open("form_sections", unique(hidden))
    })
    asked <- shiny::reactive(shiny::isTruthy(input$score))
    ready <- shiny::reactive(asked() && !length(scored()$errors))
    output$form_errors <- shiny::renderUI({
      e <- if (asked()) scored()$errors
      if (!length(e)) return(NULL)
      app_note(
        kind = "error",
        htmltools::strong("Please correct:"),
        htmltools::tags$ul(lapply(names(e), function(n) {
          htmltools::tags$li(htmltools::tags$a(href = paste0("#in_", n), e[[n]]))
        }))
      )
    })
    output$stale <- shiny::renderUI(
      if (!asked() || identical(current(), scored()$values)) {
        NULL
      } else {
        app_note("The inputs have changed. Choose Estimate to update the result.")
      }
    )
    waiting <- function() {
      if (asked()) {
        htmltools::p(
          class = "empty",
          "No estimate yet. Correct the inputs listed in the form, then choose Estimate."
        )
      } else {
        htmltools::div(
          class = "empty",
          htmltools::h2("No estimate yet"),
          htmltools::p("Set the main inputs or start from an example, then choose Estimate.")
        )
      }
    }
    output$risk_card <- shiny::renderUI(if (ready()) app_risk_card(scored(), bundle) else waiting())
    output$mark_card <- shiny::renderUI(if (ready()) app_mark_card(scored()) else NULL)
    output$reasons <- shiny::renderUI(if (ready()) app_reasons_card(scored(), fields) else NULL)

    # Models
    output$roc <- shiny::renderPlot(
      app_plot_roc(bundle$tables$curves),
      res = 96,
      alt = "ROC curve of the final risk model on test records, well above the diagonal"
    )
    output$pr <- shiny::renderPlot(
      {
        k <- bundle$tables$classification
        app_plot_pr(bundle$tables$curves, k$prevalence[1])
      },
      res = 96,
      alt = "Precision and recall of the final risk model on test records. Precision falls as more failing students are found"
    )
    output$calibration <- shiny::renderPlot(
      app_plot_calibration(bundle$tables$reliability),
      res = 96,
      alt = "Estimated risk against the share of test students who failed. Points lie close to the diagonal"
    )

    # Costs
    cost_problems <- shiny::reactive(
      app_check_costs(
        input$cost_missed, input$cost_false, input$works, input$capacity, input$cost_help
      )
    )
    costs <- shiny::reactive({
      shiny::req(!is.null(bundle$scenario), input$rule, !length(cost_problems()))
      app_costs(
        bundle, input$cost_missed, input$cost_false, input$works / 100, input$capacity / 100,
        if (input$rule == "own") input$own / 100, input$cost_help
      )
    })
    shiny::observeEvent(input$cost_reset, {
      shiny::updateNumericInput(session, "cost_missed", value = bundle$policy$missed)
      shiny::updateNumericInput(session, "cost_false", value = bundle$policy$false)
      shiny::updateNumericInput(session, "cost_help", value = 0)
      for (n in c("works", "capacity")) shiny::updateNumericInput(session, n, value = 100)
      shiny::updateSelectInput(session, "rule", selected = "formula")
      shiny::updateSliderInput(session, "own", value = 13)
    })
    output$cost_metrics <- shiny::renderUI({
      a <- costs()
      a <- a[a$rule == "chosen", ]
      htmltools::div(
        class = "metrics",
        app_metric(
          "Failing students found", app_pct(a$recall, 1),
          sprintf("%s of %s (recall)", app_num(a$caught), app_num(a$failing))
        ),
        app_metric(
          "Alerts that are right", if (is.na(a$precision)) "no alerts" else app_pct(a$precision, 1),
          sprintf("%s false alerts (precision)", app_num(a$false_alerts))
        ),
        app_metric(
          "Students alerted", app_num(a$alerts),
          sprintf("%s of %s students", app_pct(a$alert_share, 1), app_num(a$students))
        ),
        app_metric("Cost per 1,000 students", app_num(a$cost_per_1000), "Invented units, not money")
      )
    })
    output$cost_summary <- shiny::renderUI({
      e <- cost_problems()
      if (length(e)) {
        return(
          app_note(
            kind = "error",
            htmltools::strong("Please correct:"),
            htmltools::tags$ul(lapply(e, htmltools::tags$li))
          )
        )
      }
      z <- costs()
      a <- z[z$rule == "chosen", ]
      b <- z[z$rule == "half", ]
      change <- a$cost_per_1000 / b$cost_per_1000 - 1
      better <- app_cheaper(z, input$capacity / 100)
      if (!is.finite(a$cutoff)) {
        return(htmltools::p(
          class = "count",
          sprintf(
            "With these assumptions an alert costs more than it can save, even for a student who is sure to fail. So nobody is alerted, and the cost is %s units per 1,000 students.",
            app_num(a$cost_per_1000)
          )
        ))
      }
      htmltools::p(
        class = "count",
        sprintf(
          "Your rule alerts at a risk of %s or more%s. It costs %s a 50%% limit.",
          app_pct(a$cutoff, 1),
          if (input$capacity < 100) ", highest risks first" else "",
          if (abs(change) < .005) {
            "about the same as"
          } else {
            sprintf("%s %s than", app_pct(abs(change)), if (change < 0) "less" else "more")
          }
        ),
        if (!is.na(better)) {
          htmltools::strong(
            sprintf(
              " With these costs, \"%s\" would cost less.",
              c(half = "50% limit", all = "Alert everyone", none = "Alert no one")[[better]]
            )
          )
        }
      )
    })
    output$cost_table <- shiny::renderUI({
      z <- costs()
      limited <- input$capacity < 100
      app_table(
        data.frame(
          Rule = c(
            "Your rule",
            "50% limit",
            paste0("Alert everyone", if (limited) " (ignores the limit)"),
            "Alert no one"
          ),
          "Alert from risk" = c(
            if (is.finite(z$cutoff[1])) app_pct(z$cutoff[1], 1) else "never", "50%", "always", "never"
          ),
          "Failing students found" = app_pct(z$recall, 1),
          "Alerts that are right" = ifelse(is.na(z$precision), "no alerts", app_pct(z$precision, 1)),
          Alerts = app_num(z$alerts),
          "Failing students missed" = app_num(z$missed_failures),
          "False alerts" = app_num(z$false_alerts),
          "Units per 1,000 students" = app_num(z$cost_per_1000),
          check.names = FALSE
        ),
        sprintf(
          "Simulated costs for %s synthetic students, of whom %s fail",
          app_num(z$students[1]),
          app_num(z$failing[1])
        ),
        c(
          "Alert from risk", "Failing students found", "Alerts that are right", "Alerts",
          "Failing students missed", "False alerts", "Units per 1,000 students"
        ),
        1
      )
    })
    output$cost_matrix <- shiny::renderUI({
      z <- costs()[1:2, ]
      cleared <- z$students - z$failing - z$false_alerts
      app_table(
        data.frame(
          Outcome = c("Fails", "Passes"),
          "Your rule: alert" = app_num(c(z$caught[1], z$false_alerts[1])),
          "Your rule: no alert" = app_num(c(z$missed_failures[1], cleared[1])),
          "50% limit: alert" = app_num(c(z$caught[2], z$false_alerts[2])),
          "50% limit: no alert" = app_num(c(z$missed_failures[2], cleared[2])),
          check.names = FALSE
        ),
        "Confusion matrices: number of students",
        c("Your rule: alert", "Your rule: no alert", "50% limit: alert", "50% limit: no alert")
      )
    })
    cost_curve <- shiny::reactive({
      shiny::req(!length(cost_problems()))
      app_cost_curve(
        bundle, input$cost_missed, input$cost_false, input$works / 100, input$capacity / 100,
        input$cost_help
      )
    })
    output$reach_plot <- shiny::renderPlot(
      app_plot_reach(cost_curve(), costs()),
      res = 96,
      alt = shiny::reactive({
        z <- costs()
        sprintf(
          "Failing students found and students alerted at every limit. Your rule finds %s and alerts %s; a 50%% limit finds %s and alerts %s.",
          app_pct(z$recall[1]), app_pct(z$alert_share[1]), app_pct(z$recall[2]), app_pct(z$alert_share[2])
        )
      })
    )
    output$cost_plot <- shiny::renderPlot(
      app_plot_costs(cost_curve(), costs()),
      res = 96,
      alt = shiny::reactive({
        z <- costs()
        sprintf(
          "Cost by alert limit. Your rule (%s) costs %s units per 1,000 students; a 50%% limit costs %s.",
          if (is.finite(z$cutoff[1])) paste("alert from", app_pct(z$cutoff[1], 1)) else "never alert",
          app_num(z$cost_per_1000[1]),
          app_num(z$cost_per_1000[2])
        )
      })
    )

    # Limits
    output$group_table <- shiny::renderUI({
      shiny::req(input$group_input %in% bundle$tables$group_rates$input)
      z <- app_group_errors(bundle, input$group_input)
      app_table(
        z,
        paste("Mistakes by", tolower(app_field(fields, input$group_input)$label), "on validation records"),
        names(z)[-1]
      )
    })
    output$version <- shiny::renderUI({
      shiny::req(root)
      changed <- app_stale(root, bundle)
      if (length(changed)) {
        htmltools::strong(
          sprintf(
            "%s. %d source files changed after export; run the dashboard step again.",
            bundle$version,
            length(changed)
          )
        )
      } else {
        here <- sum(file.exists(file.path(root, bundle$sources$path)))
        sprintf(
          "%s. %d of %d source files are in this folder and match the exported copy. %s.",
          bundle$version,
          here,
          nrow(bundle$sources),
          R.version.string
        )
      }
    })
    output$report_text <- shiny::renderUI({
      shiny::req(root, input$report %in% bundle$reports$path)
      htmltools::HTML(app_report_html(root, input$report))
    })
    output$report_file <- shiny::downloadHandler(
      filename = function() basename(input$report),
      content = function(file) {
        stopifnot(input$report %in% bundle$reports$path)
        file.copy(file.path(root, input$report), file)
      }
    )
  }
}
