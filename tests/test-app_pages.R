# Tests for the pages of the app: what each page must show, and that it matches the saved tables.
root <- workspace_root()
app <- new.env(parent = globalenv())
for (f in file.path(root, "dashboard/modules", c("logic.R", "plots.R", "ui.R", "server.R"))) {
  sys.source(f, envir = app)
}
for (f in file.path(root, app$app_modules())) sys.source(f, envir = app)
bundle <- app$app_load(root)
saved <- function(path) utils::read.csv(file.path(root, path), stringsAsFactors = FALSE)
html <- function(x) as.character(htmltools::renderTags(x)$html)
near <- function(a, b, tolerance = 1e-9) {
  expect_equal(unname(a), unname(b), tolerance = tolerance)
}

test_that("the first page shows the four key figures with their source", {
  page <- html(app$app_overview(bundle))
  expect_length(gregexpr("class=\"metric\"", page, fixed = TRUE)[[1]], 4L)
  score <- bundle$tables$regression
  risk <- bundle$tables$classification
  for (text in c(
    "40,248", app$app_pct(mean(bundle$students$pass_status == "Fail"), 1),
    app$app_num(score$rmse[score$configuration == "selected"], 2),
    app$app_num(risk$roc_auc[risk$configuration == "selected"], 3), "test records", "95% interval"
  )) expect_match(page, text, fixed = TRUE)
})

test_that("links with the exam mark equal the saved correlations", {
  z <- app$app_links(bundle$students, bundle$fields)
  known <- saved("outputs/eda/tables/correlation_ranking.csv")
  known <- known[match(z$name, known$variable), ]
  expect_false(anyNA(known$variable))
  expect_true(all(known$role == "candidate_predictor"))
  near(z$r, known$pearson)
  expect_identical(z$n, known$n_pairs)
  expect_false(is.unsorted(rev(abs(z$r))))
  expect_null(app$app_links(bundle$students[1:2, ], bundle$fields))
  same <- bundle$students[bundle$students$age == 15, ]
  expect_false("age" %in% app$app_links(same, bundle$fields)$name)
})

test_that("the strongest links between inputs come from the saved table", {
  z <- app$app_input_links(bundle)
  known <- saved("outputs/eda/tables/correlation_predictor_pairs.csv")
  expect_gte(nrow(z), 3L)
  expect_false(any(z$a == z$b))
  expect_false(anyDuplicated(paste(pmin(z$a, z$b), pmax(z$a, z$b))) > 0)
  for (i in seq_len(nrow(z))) {
    near(z$r[i], known$correlation[known$variable_x == z$a[i] & known$variable_y == z$b[i]])
  }
  expect_true(all(abs(z$r) >= .1))
})

test_that("group averages have intervals and the explore page follows the filters", {
  z <- app$app_groups(bundle$students, "exam_difficulty", bundle$fields)
  hard <- bundle$students$exam_score[bundle$students$exam_difficulty == "Hard"]
  ci <- stats::t.test(hard)$conf.int
  near(unlist(z[z$group == "Hard", c("mark_low", "mark_high")]), as.numeric(ci), 1e-6)
  one <- app$app_groups(bundle$students[1, ], "exam_difficulty", bundle$fields)
  expect_true(is.na(one$mark_low))
  shiny::testServer(app$app_server(bundle), {
    session$setInputs(explore_by = "exam_difficulty", explore_measure = "failed")
    expect_match(output$explore_split$html, "22.5%", fixed = TRUE)
    expect_match(output$links_table$html, "Previous exam mark", fixed = TRUE)
    session$setInputs(filter_exam_difficulty = "Hard", explore_measure = "mark")
    d <- bundle$students[bundle$students$exam_difficulty == "Hard", ]
    expect_match(output$explore_split$html, app$app_pct(mean(d$pass_status == "Fail"), 1), fixed = TRUE)
  })
})

test_that("each test family has a chart and a sentence that agree with the table", {
  z <- bundle$tests
  for (k in unique(z$family)) {
    d <- z[z$family == k, ]
    text <- app$app_tests_summary(d)
    expect_match(text, sprintf("%d of %d", sum(d$clear), nrow(d)), fixed = TRUE)
    expect_s3_class(app$app_plot_effects(d), "ggplot")
  }
  expect_no_match(app$app_tests_summary(z), "NA")
})

test_that("the models page compares every saved model and shows the confusion matrix", {
  page <- html(app$app_models(bundle))
  known <- saved("outputs/comparison/model_comparison.csv")
  for (kind in c("regression", "classification")) {
    z <- app$app_model_table(bundle, kind)
    k <- known[known$kind == kind, ]
    expect_identical(nrow(z), nrow(k))
    expect_false(anyNA(z$Model))
    expect_false(is.unsorted(as.numeric(z[["Validation error"]])))
    for (name in z$Model) expect_match(page, name, fixed = TRUE)
  }
  k <- bundle$tables$classification[bundle$tables$classification$configuration == "selected", ]
  z <- app$app_confusion(k)
  expect_identical(sum(as.integer(gsub(",", "", unlist(z[-1])))), 6039L)
  expect_match(page, app$app_num(k$fn), fixed = TRUE)
  expect_identical(z[["Model says fail"]], app$app_num(c(k$tp, k$fp)))
  expect_identical(z[["Model says pass"]], app$app_num(c(k$fn, k$tn)))
  expect_identical(z$Outcome, c("Really failed", "Really passed"))
  expect_match(page, "Predict page uses", fixed = TRUE)
  expect_match(page, "regression_residuals.png", fixed = TRUE)
})

test_that("components, posterior distributions and student intervals are shown", {
  page <- html(app$app_methods(bundle))
  for (figure in c("scree", "loadings", "biplot", "posterior", "student_risk")) {
    expect_match(page, paste0("/", figure, ".png"), fixed = TRUE)
  }
})

test_that("the simulator shows recall, precision, alerts and cost, and keeps test results fixed", {
  fixed <- html(app$app_costs_page(bundle))
  known <- saved("outputs/decision/reused_test_policies.csv")
  known <- known[known$policy == "analytic", ]
  expect_identical(unique(known$source), "phase4")
  expect_match(fixed, "Classical model, 6,039 test records", fixed = TRUE)
  expect_match(fixed, "do not change", fixed = TRUE)
  expect_match(fixed, app$app_num(known$cost_per_1000), fixed = TRUE)
  shiny::testServer(app$app_server(bundle), {
    set <- function(...) {
      x <- list(cost_missed = 100, cost_false = 15, cost_help = 0, works = 100, capacity = 100,
        rule = "formula", own = 13)
      do.call(session$setInputs, utils::modifyList(x, list(...)))
    }
    set()
    z <- app$app_costs(bundle, 100, 15)
    for (text in c(app$app_pct(z$recall[1], 1), app$app_pct(z$precision[1], 1), app$app_num(z$alerts[1]))) {
      expect_match(output$cost_metrics$html, text, fixed = TRUE)
    }
    cards <- strsplit(output$cost_metrics$html, "class=\"metric\"", fixed = TRUE)[[1]]
    card <- function(name) cards[grepl(name, cards, fixed = TRUE)]
    expect_match(card("Failing students found"), app$app_pct(z$recall[1], 1), fixed = TRUE)
    expect_match(card("Alerts that are right"), app$app_pct(z$precision[1], 1), fixed = TRUE)
    first <- output$cost_metrics$html
    set(rule = "own", own = 60)
    expect_false(identical(output$cost_metrics$html, first))
    set()
    expect_identical(output$cost_metrics$html, first)
    set(cost_help = 1e5)
    expect_match(output$cost_metrics$html, "no alerts", fixed = TRUE)
    set(cost_missed = -1)
    expect_match(output$cost_summary$html, "Please correct", fixed = TRUE)
  })
})

test_that("the limits page covers origin, limits, groups, use and the steps before real use", {
  page <- html(app$app_limits(bundle))
  for (text in c(
    "Where the data come from", "What the results cannot show", "Mistakes by group", "Right and wrong uses",
    "Before any real use", "punish", "None of these steps has been done"
  )) expect_match(page, text, fixed = TRUE)
  known <- saved("outputs/groups/group_rates.csv")
  z <- app$app_group_errors(bundle, "gender")
  expect_identical(z[["False alerts"]][z$Group == "Other"], "too few")
  known <- known[known$records == "validation" & known$input == "gender" & known$group == "Male", ]
  expect_match(z[["False alerts"]][z$Group == "Male"], app$app_pct(known$false_alerts, 1), fixed = TRUE)
  expect_false("NA" %in% unlist(z))
  device <- app$app_group_errors(bundle, "device_availability")
  expect_true("None" %in% device$Group)
})

test_that("navigation names exist, and the menu has enough contrast", {
  page <- html(app$app_ui(bundle))
  tabs <- unique(regmatches(page, gregexpr("data-value=\"[^\"]+\"", page))[[1]])
  tabs <- gsub("data-value=|\"", "", tabs)
  code <- paste(readLines(file.path(root, "dashboard/modules/server.R")), collapse = "\n")
  used <- regmatches(code, gregexpr("go\\(\"[a-z_]+\", \"[^\"]+\"", code))[[1]]
  expect_true(all(gsub(".*, \"|\"$", "", used) %in% tabs))
  expect_match(page, "EduRisk Analytics", fixed = TRUE)
  css <- paste(readLines(file.path(root, "www/app.css")), collapse = "\n")
  colour <- function(name) sub(sprintf(".*--%s: *(#[0-9a-f]{6}).*", name), "\\1", css)
  light <- function(hex) {
    v <- grDevices::col2rgb(hex)[, 1] / 255
    sum(c(.2126, .7152, .0722) * ifelse(v <= .03928, v / 12.92, ((v + .055) / 1.055)^2.4))
  }
  contrast <- function(a, b) {
    v <- sort(c(light(colour(a)), light(colour(b))))
    (v[2] + .05) / (v[1] + .05)
  }
  expect_gt(contrast("navy", "nav-text"), 4.5)
  expect_gt(contrast("navy-active", "nav-active-text"), 4.5)
  expect_gt(contrast("page", "muted"), 4.5)
  expect_gt(contrast("page", "blue"), 4.5)
})

test_that("a missing data file gives a readable page, and scoring is repeatable", {
  page <- html(app$app_problem("The app data file is missing."))
  expect_match(page, "cannot start", fixed = TRUE)
  expect_match(page, "The app data file is missing.", fixed = TRUE)
  code <- paste(readLines(file.path(root, "app.R")), collapse = "\n")
  expect_match(code, "app_problem", fixed = TRUE)
  expect_match(code, "shiny.sanitize.errors = TRUE", fixed = TRUE)
  d <- app$app_record(bundle$examples[[1]], bundle$fields)
  expect_identical(app$app_score_risk(d, bundle), app$app_score_risk(d, bundle))
})

test_that("Bayesian models are not called similar to a model they were not compared with", {
  z <- app$app_model_table(bundle, "classification")
  z <- z[grepl("^Bayesian", z$Model), ]
  expect_identical(nrow(z), 2L)
  expect_identical(unique(z$Result), "Similar to classical*")
  expect_match(html(app$app_models(bundle)), "* Compared with the classical model", fixed = TRUE)
})

test_that("values that round to zero have no minus sign", {
  expect_identical(app$app_num(c(-0.001, 0.001, -0.01), 2), c("0.00", "0.00", "-0.01"))
  z <- app$app_links(bundle$students, bundle$fields)
  drawn <- ggplot2::ggplot_build(app$app_plot_links(z))$data
  labels <- unlist(lapply(drawn, function(k) k$label))
  expect_length(labels, nrow(z))
  expect_false("-0.00" %in% labels)
})

test_that("the model comparison can be read in the app", {
  expect_true("reports/model_comparison.md" %in% bundle$reports$path)
})

test_that("chart labels stay inside the picture on a phone", {
  room <- function(plot, width) {
    file <- tempfile(fileext = ".png")
    grDevices::png(file, width = width, height = 480, res = 96)
    on.exit({
      grDevices::dev.off()
      unlink(file)
    })
    built <- ggplot2::ggplotGrob(plot)
    fixed <- sum(grid::convertWidth(built$widths, "inches", valueOnly = TRUE))
    width / 96 - fixed
  }
  z <- bundle$tests
  for (k in unique(z$family)) {
    d <- z[z$family == k, ]
    plot <- app$app_plot_effects(d, narrow = TRUE)
    titles <- unlist(strsplit(as.character(ggplot2::label_wrap_gen(app$APP_NARROW)(
      data.frame(x = unique(app$APP_MEASURES[d$effect_label]))
    )$x), "\n"))
    size <- max(graphics::strwidth(c(titles, plot$labels$x), units = "inches", font = 2))
    expect_gt(room(plot, 317), size)
  }
  mixed <- z[z$family == "cohort_context", ]
  heights <- ggplot2::ggplotGrob(app$app_plot_effects(mixed, narrow = TRUE))$heights
  rows <- as.numeric(heights[grid::unitType(heights) == "null"])
  expect_gt(max(rows), min(rows))
  links <- app$app_plot_links(app$app_links(bundle$students, bundle$fields))
  space <- room(links, 317)
  view <- ggplot2::ggplot_build(links)$layout$panel_params[[1]]$x.range
  drawn <- ggplot2::ggplot_build(links)$data[[3]]
  free <- (view[2] - drawn$x) / diff(view) * space
  expect_gt(min(free), .42)
})

test_that("chart labels of neighbouring rows do not touch on a phone", {
  z <- bundle$tests
  for (k in unique(z$family)) {
    d <- z[z$family == k, ]
    lines <- lengths(strwrap(paste0(d$outcome, ". ", d$topic), app$APP_NARROW, simplify = FALSE))
    row <- app$app_effects_height(d[c(1, seq_len(nrow(d))), ], TRUE) - app$app_effects_height(d, TRUE)
    # A line of text needs 15 pixels; at least 10 pixels stay free.
    expect_gte(row, 15 * max(lines) + 10)
  }
})
