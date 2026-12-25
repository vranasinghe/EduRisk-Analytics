# Error rates by group of students, use of background information, and signs of leaks.
root <- workspace_root()
source(file.path(root, "R/groups_pipeline.R"))
load_group_modules(root, envir = globalenv())
saved <- function(name) utils::read.csv(file.path(root, "outputs/groups", paste0(name, ".csv")))
page <- function(path) paste(readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
s <- group_config(root)

example <- function(n = 4000) {
  set.seed(8)
  d <- data.frame(group = sample(c("a", "b", "c", "tiny"), n, TRUE, c(.5, .3, .19, .01)))
  d$p <- stats::rbeta(n, 1, 3)
  d$fail <- stats::rbinom(n, 1, d$p)
  d
}

test_that("rates of a group are counted correctly", {
  few <- utils::modifyList(s, list(min_failing = 1, min_passing = 1, cutoff = .5))
  z <- group_rates(
    actual = c(1, 1, 1, 0, 0, 1, 0), p = c(.9, .6, .2, .7, .1, .5, .4),
    group = c("a", "a", "a", "a", "a", "b", "b"), few
  )
  a <- z[z$group == "a", ]
  expect_equal(a$students, 5)
  expect_equal(a$failing, 3)
  expect_equal(a$missed, 1 / 3)
  expect_equal(a$false_alerts, 1 / 2)
  expect_equal(a$alert_share, 3 / 5)
  expect_equal(a$precision, 2 / 3)
  expect_equal(a$level, 3 / 5 - .5)
  expect_equal(a$expected_missed, .3 / 2.5)
  expect_equal(a$expected_false_alerts, (.1 + .4 + .3) / 2.5)
  expect_equal(z$missed[z$group == "b"], 0)
})

test_that("small groups show their size and nothing else", {
  d <- example()
  z <- group_rates(d$fail, d$p, d$group, s)
  tiny <- z[z$group == "tiny", ]
  expect_false(tiny$enough)
  expect_true(tiny$students > 0)
  expect_true(all(is.na(tiny[setdiff(names(z), c("group", "students", "enough"))])))
  gaps <- group_gaps(d$fail, d$p, d$group, s)
  expect_false("tiny" %in% gaps$group)
  expect_setequal(gaps$group, c("a", "b", "c"))
})

test_that("each group is compared with all other students", {
  d <- example()
  z <- group_gaps(d$fail, d$p, d$group, s)
  one <- z[z$group == "b" & z$measure == "missed", ]
  i <- d$fail == 1
  x <- c(sum(d$p[i & d$group == "b"] < s$cutoff), sum(d$p[i & d$group != "b"] < s$cutoff))
  n <- c(sum(i & d$group == "b"), sum(i & d$group != "b"))
  again <- suppressWarnings(stats::prop.test(x, n, correct = FALSE))
  expect_equal(one$difference, x[1] / n[1] - x[2] / n[2])
  expect_equal(one$p_value, again$p.value)
  expect_true(one$conf_low < one$difference && one$difference < one$conf_high)
  level <- z[z$group == "b" & z$measure == "level", ]
  t <- stats::t.test((d$fail - d$p)[d$group == "b"], (d$fail - d$p)[d$group != "b"])
  expect_equal(level$difference, unname(diff(rev(t$estimate))))
  expect_equal(level$p_value, t$p.value, tolerance = .05)
})

test_that("two groups give one comparison, and none if one of them is too small", {
  d <- example()
  two <- ifelse(d$group == "a", "a", "others")
  z <- group_gaps(d$fail, d$p, two, s)
  expect_equal(nrow(z), 3)
  expect_identical(unique(z$group), "a")
  expect_equal(nrow(group_gaps(d$fail, d$p, ifelse(d$group == "tiny", "a", "b"), s)), 0)
})

test_that("a real gap is found and equal treatment is not called a gap", {
  d <- example(20000)
  fair <- group_judge(group_gaps(d$fail, d$p, d$group, s), s)
  expect_false(any(fair$verdict %in% c("Clear gap", "Gap of unclear size")))
  hidden <- d$p * ifelse(d$group == "b", .4, 1)
  found <- group_judge(group_gaps(d$fail, hidden, d$group, s), s)
  expect_identical(found$verdict[found$group == "b" & found$measure == "level"], "Clear gap")
  expect_identical(found$verdict[found$group == "b" & found$measure == "missed"], "Clear gap")
})

test_that("the words follow the plan", {
  words <- function(d, low, high, p) group_words(d, low, high, p, margin = .05, alpha = .05)
  expect_identical(words(.08, .04, .12, .001), "Clear gap")
  expect_identical(words(-.08, -.12, -.04, .001), "Clear gap")
  expect_identical(words(.04, .02, .06, .001), "Gap of unclear size")
  expect_identical(words(.02, .01, .03, .001), "Small gap")
  expect_identical(words(.01, -.02, .04, .5), "No large gap")
  expect_identical(words(.03, -.02, .08, .5), "Unclear")
  expect_identical(words(.08, .01, .15, .2), "Unclear")
})

test_that("the plan and its settings cannot be changed unnoticed", {
  copy <- file.path(tempdir(), "groups_lock")
  for (f in c("docs", "config", "outputs/groups")) dir.create(file.path(copy, f), recursive = TRUE, showWarnings = FALSE)
  files <- c("docs/GROUP_CHECK_PLAN.md", "config/group_check_settings.csv", "outputs/groups/plan_freeze.csv")
  file.copy(file.path(root, files), file.path(copy, files), overwrite = TRUE)
  expect_equal(group_config(copy)$min_failing, 100)
  cat("\"extra\",\"1\"\n", file = file.path(copy, files[2]), append = TRUE)
  expect_error(group_config(copy), "changed after")
})

test_that("missing values are a group and ages are joined as planned", {
  d <- data.frame(
    gender = "Other", age = c(14L, 17L, 18L), school_type = "Public", family_income = "Low",
    parent_education = c(NA, "Master", "Master"), urban_rural = "Rural", internet_access = c(0L, 1L, 1L),
    device_availability = "None", private_tuition = c(1L, 0L, 0L)
  )
  z <- group_labels(d)
  expect_identical(z$age, c("14 to 17", "14 to 17", "18 to 20"))
  expect_identical(z$parent_education[1], "Not recorded")
  expect_identical(z$internet_access, c("No", "Yes", "Yes"))
  expect_setequal(names(z), names(GROUP_INPUTS))
  d$age[1] <- 25L
  expect_error(group_labels(d), "age")
})

test_that("saved groups add up to all records and hide small groups", {
  r <- saved("group_rates")
  expect_setequal(r$records, c("validation", "unused_training"))
  total <- c(validation = 6036, unused_training = 18173)
  for (k in names(total)) for (v in names(GROUP_INPUTS)) {
    expect_equal(sum(r$students[r$records == k & r$input == v]), total[[k]])
  }
  small <- !r$enough
  expect_true(any(small))
  expect_true(all(is.na(r[small, c("failing", "missed", "false_alerts", "level", "roc_auc")])))
  expect_true(all(r$failing[!small] >= 100 & r$students[!small] - r$failing[!small] >= 100))
  m <- utils::read.csv(file.path(root, "outputs/decision/confusion_matrices.csv"))
  m <- m[m$records == "validation" & m$limit < .5, ]
  z <- r[r$records == "validation" & r$input == "family_income", ]
  expect_equal(sum(z$missed * z$failing), m$missed)
  expect_equal(sum(z$false_alerts * (z$students - z$failing)), m$false_alerts)
})

test_that("saved verdicts follow from the saved numbers", {
  g <- saved("group_gaps")
  v <- g[g$records == "validation", ]
  expect_equal(v$p_holm, stats::p.adjust(v$p_value, "holm"))
  margin <- ifelse(v$measure == "level", .03, .05)
  expect_identical(v$verdict, unname(mapply(
    group_words, v$difference, v$conf_low, v$conf_high, v$p_holm, margin, .05
  )))
  u <- g[g$records == "unused_training", ]
  u <- u[match(paste(v$input, v$group, v$measure), paste(u$input, u$group, u$measure)), ]
  gap <- v$verdict %in% c("Clear gap", "Gap of unclear size", "Small gap")
  same <- !is.na(u$conf_low) & sign(u$difference) == sign(v$difference) & (u$conf_low > 0 | u$conf_high < 0)
  expect_identical(as.logical(v$confirmed)[gap], same[gap])
  expect_true(all(is.na(v$confirmed[!gap])))
})

test_that("the smaller models leave out exactly the planned inputs", {
  z <- saved("fewer_inputs")
  expect_setequal(z$model, c("all_inputs", "no_background", "no_doubtful_timing"))
  expect_equal(z$inputs[match(c("all_inputs", "no_background", "no_doubtful_timing"), z$model)], c(36, 27, 31))
  old <- utils::read.csv(file.path(root, "outputs/models/selection.csv"))
  old <- old[old$kind == "classification" & old$configuration == "full", ]
  expect_equal(z$validation[z$model == "all_inputs"], old$validation)
  expect_equal(z$cv_mean[z$model == "all_inputs"], old$cv_mean)
})

test_that("the leak search covers every input and can find a leak", {
  z <- saved("leak_search")
  expect_equal(sum(z$used), 36)
  control <- z[!z$used, ]
  expect_identical(control$input, "questions_correct")
  expect_gt(control$roc_auc, .95)
  expect_identical(as.logical(z$flagged), z$roc_auc >= .8)
})

test_that("the report covers every topic and does not call the model fair", {
  text <- page("reports/responsible_use.md")
  for (topic in c(
    "What this project is for", "Made-up data", "Leaks and timing", "Who is in the data",
    "Background information", "Errors by group", "Are the risks right", "How sure is the model",
    "Other students", "Risks of automatic decisions", "Before any real use"
  )) expect_match(text, paste0("## ", topic), fixed = TRUE)
  expect_match(text, "does not show that the model is fair", fixed = TRUE)
  expect_match(text, "never", fixed = TRUE)
  expect_false(grepl("\\b(NA|NaN|Inf)\\b", text))
  small <- saved("group_rates")
  expect_match(text, "too few", fixed = TRUE)
})

test_that("model cards and the app no longer say that groups were not compared", {
  for (f in c("reports/model_card_failure.md", "reports/model_card_bayesian.md")) {
    expect_no_match(page(f), "not compared between groups")
    expect_match(page(f), "responsible_use.md", fixed = TRUE)
  }
  ui <- page("dashboard/modules/ui.R")
  expect_no_match(ui, "has not been tested")
  bundle <- readRDS(file.path(root, "dashboard/data/app_bundle.rds"))
  expect_true("reports/responsible_use.md" %in% bundle$reports$path)
})

test_that("no test record is used", {
  code <- page("R/groups_pipeline.R")
  expect_no_match(code, "test_predictions|test_vault|test_evaluation")
  path <- file.path(root, "outputs/bayesian/predictions.rds")
  skip_if_not(file.exists(path), "needs files that are only on the owner's computer")
  split <- utils::read.csv(file.path(root, "outputs/models/split_manifest.csv"))
  used <- group_load_data(root)
  ids <- unlist(lapply(used$parts, function(z) z$data$student_id))
  expect_false(any(ids %in% split$student_id[split$partition == "test"]))
})

test_that("the app serves the charts of every report it shows", {
  app <- new.env()
  sys.source(file.path(root, "dashboard/modules/logic.R"), envir = app)
  bundle <- readRDS(file.path(root, "dashboard/data/app_bundle.rds"))
  served <- app$app_figure_folders(root, bundle)
  for (path in bundle$reports$path) {
    html <- app$app_report_html(root, path)
    links <- regmatches(html, gregexpr('src="[^"]+"', html))[[1]]
    links <- gsub('src="|"', "", links)
    expect_true(all(dirname(links) %in% names(served)), info = path)
    expect_true(all(file.exists(file.path(root, served[dirname(links)], basename(links)))), info = path)
  }
  expect_match(page("app.R"), "app_figure_folders(root, bundle)", fixed = TRUE)
})
