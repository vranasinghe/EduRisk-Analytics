# Figures and the report on responsible use. All numbers come from saved result tables.

GROUP_MEASURES <- c(
  missed = "Missed failures", false_alerts = "False alerts", level = "Wrong level of risk"
)
GROUP_INCOME <- c("Low", "Lower-Middle", "Middle", "Upper-Middle", "High")

group_percent <- function(x, digits = 1) paste0(pca_number(100 * x, digits), "%")
group_count <- function(x) format(round(x), big.mark = ",", trim = TRUE)
group_points <- function(x) paste0(ifelse(x > 0, "+", ""), pca_number(100 * x, 1))

# ---- Figures ----------------------------------------------------------------------------------
group_income_figure <- function(rates) {
  z <- rates[rates$records == "validation" & rates$input == "family_income", ]
  z <- z[match(GROUP_INCOME, z$group), ]
  part <- function(label, value, low, high, expected) {
    data.frame(
      group = factor(z$group, levels = rev(GROUP_INCOME)), measure = label, value = z[[value]],
      low = z[[low]], high = z[[high]], expected = z[[expected]]
    )
  }
  labels <- c("Passing students with a false alert", "Failing students without an alert")
  d <- rbind(
    part(labels[1], "false_alerts", "false_low", "false_high", "expected_false_alerts"),
    part(labels[2], "missed", "missed_low", "missed_high", "expected_missed")
  )
  d$measure <- factor(d$measure, levels = labels)
  ggplot2::ggplot(d, ggplot2::aes(value, group)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = low, xend = high, yend = group), colour = PCA_BLUE, linewidth = 1
    ) +
    ggplot2::geom_point(ggplot2::aes(colour = "Observed, with 95% interval", shape = "Observed, with 95% interval"), size = 3) +
    ggplot2::geom_point(
      ggplot2::aes(expected, colour = "Expected if every risk were right", shape = "Expected if every risk were right"),
      size = 3, stroke = 1.1
    ) +
    ggplot2::facet_wrap(~measure) +
    ggplot2::scale_colour_manual(
      values = c("Observed, with 95% interval" = PCA_BLUE, "Expected if every risk were right" = PCA_ORANGE), name = NULL
    ) +
    ggplot2::scale_shape_manual(
      values = c("Observed, with 95% interval" = 16, "Expected if every risk were right" = 4), name = NULL
    ) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, .45)) +
    ggplot2::labs(
      title = sprintf(
        "Low family income: %s of passing students get a false alert. High income: %s",
        group_percent(z$false_alerts[1], 0), group_percent(z$false_alerts[5], 0)
      ),
      x = NULL, y = "Family income",
      caption = sprintf("Bayesian model, alert from 13.0%%, %s synthetic validation records.", group_count(sum(z$students)))
    ) + pca_theme() + ggplot2::theme(legend.position = "top", legend.justification = "left")
}

group_gap_figure <- function(gaps) {
  d <- gaps[gaps$records == "validation" & gaps$measure != "level", ]
  d$confirmed <- !is.na(d$confirmed) & d$confirmed
  d$name <- paste0(GROUP_INPUTS[d$input], ": ", d$group)
  d$name <- factor(d$name, levels = rev(unique(d$name)))
  d$measure <- factor(GROUP_MEASURES[d$measure], levels = GROUP_MEASURES[c("false_alerts", "missed")])
  d$kind <- ifelse(d$confirmed, "Confirmed gap", "Not confirmed")
  ggplot2::ggplot(d, ggplot2::aes(difference, name, colour = kind)) +
    ggplot2::annotate("rect", xmin = -.05, xmax = .05, ymin = -Inf, ymax = Inf, fill = "#f2f2f2") +
    ggplot2::geom_vline(xintercept = 0, colour = PCA_MUTED, linewidth = .4) +
    ggplot2::geom_segment(ggplot2::aes(x = conf_low, xend = conf_high, yend = name), linewidth = .8) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::facet_wrap(~measure) +
    ggplot2::scale_colour_manual(values = c("Confirmed gap" = PCA_ORANGE, "Not confirmed" = PCA_BLUE), name = NULL) +
    ggplot2::scale_x_continuous(
      breaks = seq(-.1, .1, .05), labels = function(x) paste0(ifelse(x > 0, "+", ""), round(100 * x))
    ) +
    ggplot2::labs(
      title = "Only family income shows confirmed gaps, and only in false alerts",
      subtitle = "Difference from all other students. Grey: less than 5 points.",
      x = "Percentage points, with 95% interval", y = NULL,
      caption = "Bayesian model, alert from 13.0%, synthetic validation records. Groups with too few failing or passing students are left out."
    ) + pca_theme() + ggplot2::theme(legend.position = "top", legend.justification = "left")
}

# ---- Report ------------------------------------------------------------------------------------
group_all_table <- function(rates) {
  z <- rates[rates$records == "validation", ]
  show <- function(x, f) ifelse(z$enough, f(x), "too few")
  pca_markdown_table(data.frame(
    Characteristic = unname(GROUP_INPUTS[z$input]),
    Group = z$group,
    Students = group_count(z$students),
    Failing = show(z$failing, group_count),
    "Missed failures" = show(z$missed, group_percent),
    "False alerts" = show(z$false_alerts, group_percent),
    "Observed minus estimated risk (points)" = show(z$level, group_points),
    check.names = FALSE
  ))
}

group_report <- function(root, t, s) {
  read <- function(path) utils::read.csv(file.path(root, "outputs", path))
  v <- t$group_rates[t$group_rates$records == "validation", ]
  g <- t$group_gaps[t$group_gaps$records == "validation", ]
  u <- t$group_gaps[t$group_gaps$records == "unused_training", ]
  # The sentences below were written for these results. Stop if the results change.
  sure <- g[which(g$confirmed), ]
  age <- g[g$input == "age" & g$measure == "level", ]
  known <- g[g$p_holm < s$alpha, ]
  key <- function(z) paste(z$input, z$group, z$measure)
  extra <- u[u$p_holm < s$alpha & !key(u) %in% key(known), ]
  few <- t$fewer_inputs
  stopifnot(
    all(sure$input == "family_income" & sure$measure == "false_alerts"), nrow(sure) == 4L,
    age$verdict == "Clear gap", !age$confirmed, !any(t$leak_search$flagged & t$leak_search$used),
    few$verdict[few$model == "no_background"] == "practically similar",
    few$verdict[few$model == "no_doubtful_timing"] == "worse"
  )
  income <- v[v$input == "family_income", ]
  income <- income[match(GROUP_INCOME, income$group), ]
  low <- income[1, ]
  high <- income[5, ]
  apart <- function(model) {
    z <- t$fewer_inputs_gaps
    z$difference[z$model == model & z$input == "family_income" & z$group == "Low" & z$measure == "false_alerts"]
  }
  row <- function(model, name) few[[name]][few$model == model]
  leak <- t$leak_search
  best <- leak[leak$used, ][1, ]
  m <- read("bayesian/metrics.csv")
  m <- m[m$predictors == "full_36" & m$model == "bayes_weak", ]
  slope <- function(k) pca_number(m$calibration_slope[m$evaluation == k], 2)
  spread <- read("bayesian/risk_spread.csv")
  suspicious <- read("data_quality/suspicious_values.csv")$n
  trial <- read("experiment/recommended_design.csv")
  trial <- trial[trial$design == "ancova", ]
  verdict <- function(k) sum(g$verdict == k)
  small <- v[!v$enough, ]
  smallest <- small[which.min(small$students), ]
  need <- s$min_failing / mean(rep(v$failing_share[v$input == "age"], v$students[v$input == "age"]))
  all_need <- need / (smallest$students / sum(v$students[v$input == "age"]))
  marks <- t$group_marks[!is.na(t$group_marks$average_error), ]
  c(
    "# Responsible use and limits",
    "",
    "Written by `R/groups_reporting.R` from saved results. **All student records are synthetic.** Nothing here describes real students.",
    "",
    "## What this project is for",
    "",
    "This is an educational and research prototype. It shows how risks could be estimated and how a **person** could use them to offer help.",
    "",
    "It must never be used to punish, grade, rank, reject or exclude a student, and never without a person who decides.",
    "",
    "## Main answers",
    "",
    sprintf(
      "- **The model gives more false alerts to students from poorer families.** %s of passing students with low family income get an alert, against %s with high income. The gap also appears on the %s other records.",
      group_percent(low$false_alerts, 0), group_percent(high$false_alerts, 0),
      group_count(sum(t$group_rates$students[t$group_rates$records == "unused_training" & t$group_rates$input == "age"]))
    ),
    sprintf(
      "- **Leaving out background information does not remove this gap.** In a model without it, low-income students still get false alerts about %s points more often than all others. The model is just as accurate.",
      pca_number(100 * apart("no_background"), 0)
    ),
    sprintf(
      "- **The model depends on inputs whose timing is doubtful.** Without five of them its error rises by %s.",
      group_percent(row("no_doubtful_timing", "validation_change"), 0)
    ),
    "- **This check does not show that the model is fair.** A good overall score does not show it either.",
    "",
    "## Errors by group",
    "",
    sprintf(
      "Nine characteristics were checked with rules fixed [before the results](../docs/GROUP_CHECK_PLAN.md). The model is the Bayesian one that the app uses, with an alert from a risk of %s. Rates are shown only for groups with at least %d failing and %d passing students. For failing students, 100 is a [published minimum](https://pmc.ncbi.nlm.nih.gov/articles/PMC4738418/), and 200 would be better; the same number was used for passing students.",
      group_percent(s$cutoff), as.integer(s$min_failing), as.integer(s$min_passing)
    ),
    "",
    "![Mistakes by family income](../outputs/groups/figures/income.png)",
    "",
    pca_markdown_table(data.frame(
      "Family income" = income$group,
      Students = group_count(income$students),
      "Really fail" = group_percent(income$failing_share),
      "Get an alert" = group_percent(income$alert_share),
      "False alerts among passing students" = group_percent(income$false_alerts),
      "Expected if every risk were right" = group_percent(income$expected_false_alerts),
      "Missed among failing students" = group_percent(income$missed),
      check.names = FALSE
    )),
    "",
    sprintf(
      "**Why?** Records with low income fail more often in this made-up data (%s against %s), so their estimated risks are higher and more of them pass the alert limit. The risks themselves are about right in both groups. If groups fail at different rates, a model with correct risks [cannot also have equal error rates](https://arxiv.org/abs/1703.00056). Which kind of equality matters is a decision for people, not for the model.",
      group_percent(low$failing_share), group_percent(high$failing_share)
    ),
    "",
    "**What it means.** An offer of help does little harm if it is wrong. A penalty or a label would hit passing students from poorer families almost twice as often.",
    "",
    "![Differences between groups](../outputs/groups/figures/gaps.png)",
    "",
    pca_markdown_table(data.frame(
      Result = c("Clear gap", "Gap of unclear size", "No large gap", "Unclear"),
      Comparisons = as.character(c(
        verdict("Clear gap"), verdict("Gap of unclear size"), verdict("No large gap"), verdict("Unclear")
      )),
      "What was found" = c(
        sprintf(
          "%d for family income (false alerts), all confirmed on the other records; 1 for age (level of risk), not confirmed",
          nrow(sure)
        ),
        "Middle income, false alerts; not confirmed",
        "The whole interval is below the gap that matters",
        "Too uncertain to say. **Unclear does not mean equal**"
      ),
      check.names = FALSE
    )),
    "",
    sprintf(
      "- **Age:** students of 14 to 17 failed %s points less often than estimated, compared with older ones. On the other records the difference was %s points and its interval includes zero.",
      pca_number(-100 * age$difference, 1),
      pca_number(-100 * u$difference[u$input == "age" & u$measure == "level"], 1)
    ),
    sprintf(
      "- **Too few students for any statement:** %s. This is a gap in the evidence, not a sign of equal treatment.",
      paste(sprintf("%s: %s (%s students)", GROUP_INPUTS[small$input], small$group, group_count(small$students)), collapse = "; ")
    ),
    sprintf(
      "- **Seen only on the other, larger set of records:** %s. These gaps are not confirmed, because the main check did not show them.",
      paste(sprintf(
        "%s: %s, %s, %s points", GROUP_INPUTS[extra$input], extra$group,
        tolower(GROUP_MEASURES[extra$measure]), group_points(extra$difference)
      ), collapse = "; ")
    ),
    "- Combinations, such as gender and income together, were not checked.",
    sprintf(
      "- **Marks:** the average error of the marks model is at most %s marks in every group, and %s to %s of the marks lie inside the 95%% range. This was only described, not tested.",
      pca_number(max(abs(marks$average_error)), 1),
      group_percent(min(marks$inside_range), 0), group_percent(max(marks$inside_range), 0)
    ),
    "",
    "## Background information",
    "",
    "Gender, age, school, family income, parents' education, place of living, internet, own device and private tuition are sensitive. Most students cannot change them.",
    "",
    pca_markdown_table(data.frame(
      "Classical failure model" = c("All 36 inputs", "Without the 9 background inputs", "Without 5 inputs of doubtful timing"),
      Inputs = few$inputs,
      "Log-loss" = pca_number(few$validation, 3),
      "ROC AUC" = pca_number(few$roc_auc, 3),
      "Failing students found" = group_percent(few$recall),
      "Students alerted" = group_percent(few$alert_share),
      check.names = FALSE
    )),
    "",
    sprintf(
      "Without the background inputs the model is equally good. A real system should therefore not collect them for the prediction. But the gap in false alerts between low-income and other students hardly changes (%s against %s points), because other inputs carry the same information. **Deleting a sensitive column does not make a model fair.** Background data are still needed to check for such gaps.",
      group_points(apart("no_background")), group_points(apart("all_inputs"))
    ),
    "",
    "The saved models keep all inputs, because only they have a test result.",
    "",
    "## Leaks and timing",
    "",
    sprintf(
      "- **No sign of a leak among the 36 inputs.** Used alone, the strongest one (%s) reaches a ROC AUC of %s. The number of correct exam answers, which is never an input, reaches %s, so this search can find a leak.",
      gsub("_", " ", best$input), pca_number(best$roc_auc, 2), pca_number(leak$roc_auc[!leak$used], 2)
    ),
    "- **The timing is not proven.** The data have no dates. Nobody can say when attendance, assignments, practice tests, preparation days or exam difficulty were known.",
    sprintf(
      "- Without these five inputs the log-loss rises by %s and the ROC AUC falls from %s to %s. A real early warning could therefore be clearly worse than the results shown here.",
      group_percent(row("no_doubtful_timing", "validation_change"), 0), pca_number(row("all_inputs", "roc_auc"), 2),
      pca_number(row("no_doubtful_timing", "roc_auc"), 2)
    ),
    "",
    "## Made-up data",
    "",
    "A program drew every value and calculated the marks with a formula. A model that finds this formula again proves little. The gap by income also comes from that program and says nothing about real families. See the [data card](../docs/data_card.md).",
    "",
    "## Who is in the data",
    "",
    "- Only undergraduate records are used.",
    sprintf("- %s of them have an age of 14 to 17, which is not realistic.", group_count(suspicious[1])),
    "- Every record has an exam mark. In real data, students who leave before the exam would be missing from such a file, although they may need help most.",
    "- Missing values were removed at random by the program. Real gaps are rarely random.",
    "",
    "## Are the risks right?",
    "",
    sprintf(
      "On average yes, but high risks are slightly too high (calibration slope %s on validation and %s on the other records; 1 is ideal). In a course where more or fewer students fail, the risks would be wrong until they are adjusted.",
      slope("validation"), slope("unused_training")
    ),
    "",
    "## How sure is the model?",
    "",
    sprintf(
      "For half of the students, the 95%% range of the risk is wider than %s percentage points. For %s of them the range includes the alert limit, so the data do not settle whether to alert. The range covers only the uncertainty inside this model, not the made-up data or another university.",
      pca_number(100 * spread$median_width, 1), group_percent(spread$undecided_share, 0)
    ),
    "",
    "## Other students",
    "",
    "The models were never checked on other data. All parts come from one file and one program. Nothing is known about other universities, countries, courses or years.",
    "",
    "## Risks of automatic decisions",
    "",
    pca_markdown_table(data.frame(
      Risk = c(
        "A person simply follows the number", "A student is labelled as weak", "Wrong alerts hit some groups more often",
        "Students are missed", "Data are used for something else", "The model becomes outdated"
      ),
      "Rule for any use" = c(
        "A trained person looks at every case and may ignore the alert. The reason is written down",
        "An alert leads only to an offer of help. The student sees it, can correct the data and can say no",
        "Error rates by group are checked every term. Alerts never lead to a disadvantage",
        "Help stays open to everyone, with or without an alert",
        "The risk is not used for grades, admission, scholarships, discipline or staff ratings, and is deleted after the course",
        "The model is checked after every exam and switched off if a limit is broken"
      ),
      check.names = FALSE
    )),
    "",
    "Laws can apply too. For example, the European Union lists some systems that [assess students](https://ai-act-service-desk.ec.europa.eu/en/education-and-vocational-training) as high-risk. This is a hint, not legal advice.",
    "",
    "## Before any real use",
    "",
    "None of these steps has been done.",
    "",
    pca_markdown_table(data.frame(
      Step = 1:7,
      "What must happen" = c(
        "Permission from the ethics committee and the data protection officer; students are informed",
        "Fix the day of the prediction and use only values known by then, with dates",
        "Collect real records from several courses and years, including students who leave",
        "Fit the model again and test it once on later terms and on another university",
        "Compare error rates between groups",
        "Test the help itself in a randomised trial",
        "Start small, with human review, complaints and a way to switch it off"
      ),
      "Passed if" = c(
        "Written approval",
        "Every input has a date before the prediction day",
        sprintf(
          "At least %d failing and 100 passing students in every group that is judged: about %s students per group if %s fail",
          as.integer(s$min_failing), group_count(need), group_percent(s$min_failing / need, 0)
        ),
        "It is better than a simple rule with earlier marks, and its risks are right",
        "No gap that the ethics committee calls unacceptable. That limit is set before the test",
        sprintf(
          "Marks or pass rates improve. The [plan](trial_protocol.md) needs about %s students",
          group_count(trial$randomised)
        ),
        "Limits for errors and complaints hold in every term"
      ),
      check.names = FALSE
    )),
    "",
    sprintf(
      "Small groups need very large studies. The smallest group here is %s of all students, so about %s students would be needed before anything could be said about it.",
      group_percent(smallest$students / sum(v$students[v$input == "age"]), 0),
      group_count(round(all_need, -3))
    ),
    "",
    "## All groups",
    "",
    "Validation records. \"Too few\" means fewer than 100 failing or 100 passing students.",
    "",
    group_all_table(t$group_rates),
    "",
    "All intervals and comparisons: [group_gaps.csv](../outputs/groups/group_gaps.csv). These validation records were used before to compare models and alert limits, so small differences mean little."
  )
}

group_write <- function(root, tables, s) {
  out <- file.path(root, "outputs/groups")
  pca_save_figure(group_income_figure(tables$group_rates), "income", out, 9, 4)
  pca_save_figure(group_gap_figure(tables$group_gaps), "gaps", out, 9, 6.6)
  con <- file(file.path(root, "reports/responsible_use.md"), "wb")
  on.exit(close(con))
  writeLines(enc2utf8(group_report(root, tables, s)), con, useBytes = TRUE)
}
