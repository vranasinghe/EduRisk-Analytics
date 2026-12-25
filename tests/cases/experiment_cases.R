# Test cases for the experimental-design module. Fixtures use textbook or hand-worked numbers;
# result cases check saved outputs.
design_close <- function(a, b, tolerance = 1e-9) {
  stopifnot(length(a) == length(b), all(abs(unname(a) - unname(b)) <= tolerance))
}

design_fails <- function(expr, pattern) {
  m <- tryCatch({
    force(expr)
    ""
  }, error = conditionMessage)
  stopifnot(grepl(pattern, m))
}

design_fixture_cases <- function(root, config) {
  s <- config$settings
  toy <- function(n = 600, seed = 1) {
    inf_seed(seed, function() {
      previous <- rnorm(n, 70, 12)
      data.frame(
        exam_score = pmin(100, pmax(0, 27 + .5 * previous + rnorm(n, 0, 13))),
        previous_exam_score = previous,
        exam_difficulty = sample(c("Easy", "Medium", "Hard"), n, TRUE)
      )
    })
  }
  list(
    "Sample size matches the textbook values 64 and 394 per group" = function() {
      stopifnot(
        design_size(.5, 1, 2, .8, .05) == 64, design_size(.2, 1, 2, .8, .05) == 394,
        design_size(.5, 1, 2, .9, .05) == 86
      )
      design_close(
        design_power(64, .5, 1, 2, .05),
        stats::power.t.test(n = 64, delta = .5, sd = 1, strict = TRUE)$power,
        1e-7
      )
    },
    "No effect gives power equal to the 5% test level, and extra model terms cost a little power" = function() {
      design_close(design_power(50, 0, 1, 2, .05), .05, 1e-9)
      stopifnot(design_power(10, 1, 1, 5, .05) < design_power(10, 1, 1, 2, .05))
    },
    "The detectable effect is the inverse of the sample size" = function() {
      d <- design_detectable(394, 1, 2, .8, .05)
      stopifnot(d <= .2, d > .199)
    },
    "Impossible planning values are refused" = function() {
      design_fails(design_size(0, 1, 2, .8, .05), "effect")
      design_fails(design_size(3, -1, 2, .8, .05), "positive")
      design_fails(design_inflate(100, 1), "below 1")
      design_fails(design_shared(3, 1), "below 1")
    },
    "Dropout, consent and sharing follow the hand calculation" = function() {
      stopifnot(
        design_inflate(85, .15) == 100, design_inflate(86, .15) == 102,
        design_inflate(70, .3) == 100
      )
      design_close(design_shared(3, .2), 2.4)
      a <- design_size(3, 16, 2, .8, .05)
      b <- design_size(design_shared(3, .2), 16, 2, .8, .05)
      stopifnot(abs(b / a - 1 / .8^2) < .01)
    },
    "Randomising tutorial groups needs more students, by about 1 + (m - 1) x ICC" = function() {
      k <- design_cluster_size(3, 16, 25, .05, .8, .05)
      n <- design_size(3, 16, 2, .8, .05)
      stopifnot(
        abs(k * 25 / (n * 2.2) - 1) < .08,
        design_cluster_power(k, 3, 16, 25, .05, .05) >= .8,
        design_cluster_power(k - 1, 3, 16, 25, .05, .05) < .8
      )
      stopifnot(design_cluster_size(3, 16, 25, .10, .8, .05) > k)
    },
    "Blocks split at the planned cut points" = function() {
      stopifnot(
        identical(
          as.character(design_block(c(10, 60, 60.1, 75, 75.1), c(60, 75))),
          c("Low", "Low", "Middle", "Middle", "High")
        )
      )
    },
    "Residual SD per design comes from the matching linear model" = function() {
      d <- toy()
      p <- design_planning(d, s)
      m <- p$designs
      d$b <- design_block(d$exam_score * 0 + d$previous_exam_score, p$cuts)
      design_close(m$residual_sd[m$design == "crd"], stats::sd(d$exam_score), 1e-9)
      design_close(
        m$residual_sd[m$design == "rcbd"],
        stats::sigma(stats::lm(exam_score ~ b, d)),
        1e-9
      )
      design_close(
        m$residual_sd[m$design == "ancova"],
        stats::sigma(stats::lm(exam_score ~ b + previous_exam_score, d)),
        1e-9
      )
      stopifnot(identical(as.numeric(m$parameters), c(2, 4, 5, 7)), all(table(d$b) == 200))
    },
    "The more complex design is chosen only when it saves at least 5%" = function() {
      pick <- function(n) design_choose(c("crd", "rcbd", "ancova"), n, .05)
      stopifnot(
        pick(c(100, 80, 70)) == "ancova", pick(c(100, 96, 97)) == "crd",
        pick(c(100, 80, 78)) == "rcbd", pick(c(100, 97, 90)) == "ancova",
        pick(c(100, 95, 95)) == "rcbd"
      )
    },
    "Randomisation is balanced in every block, repeatable and complete" = function() {
      block <- rep(c("Low", "Middle", "High"), c(101, 90, 67))
      id <- sprintf("S%03d", seq_along(block))
      a <- design_randomise(id, block, 7, c(4, 6))
      t <- table(a$block, a$group)
      stopifnot(
        identical(a$id, id),
        identical(a$block, block),
        all(abs(t[, 1] - t[, 2]) <= 3),
        identical(a, design_randomise(id, block, 7, c(4, 6))),
        !identical(a$group, design_randomise(id, block, 8, c(4, 6))$group)
      )
      design_fails(design_randomise(c("a", "a"), c("Low", "Low"), 1, 4), "unique")
      design_fails(design_randomise(c("a", "b"), c("Low", NA), 1, 4), "block")
    },
    "Randomisation leaves the session's random numbers alone" = function() {
      set.seed(5)
      a <- stats::runif(1)
      set.seed(5)
      invisible(design_randomise(1:20, rep("Low", 20), 3, 4))
      stopifnot(identical(a, stats::runif(1)))
    },
    "The planned analysis equals ordinary linear models" = function() {
      d <- toy(120, 3)
      x <- data.frame(
        score = d$exam_score,
        support = rep(0:1, 60),
        block = design_block(d$previous_exam_score, c(65, 75)),
        previous = d$previous_exam_score
      )
      z <- design_analyse(x, .05)
      f <- summary(stats::lm(score ~ support + block + previous, x))$coefficients["support", ]
      r <- z[z$design == "ancova", ]
      design_close(unlist(r[c("estimate", "se", "p")]), f[c(1, 2, 4)], 1e-9)
      a <- stats::anova(stats::lm(score ~ factor(support), x))
      design_close(z$p[z$design == "crd"], a[1, "Pr(>F)"], 1e-9)
      ci <- stats::confint(stats::lm(score ~ support + block, x))["support", ]
      design_close(unlist(z[z$design == "rcbd", c("low", "high")]), ci, 1e-9)
    },
    "Trial decision follows the rule fixed in advance" = function() {
      stopifnot(
        design_verdict(1, 5, 3) == "support raises marks",
        design_verdict(-1, 2, 3) == "an effect worth having is unlikely",
        design_verdict(-1, 4, 3) == "not settled",
        design_verdict(-5, -1, 3) == "support lowers marks"
      )
    },
    "Simulated trials keep the cap, the seed and the planned size" = function() {
      p <- design_planning(toy(), s)
      a <- design_simulate(p, 100, 3, 0, FALSE, s, 20, 4)
      stopifnot(
        nrow(a$trials) == 60,
        identical(a, design_simulate(p, 100, 3, 0, FALSE, s, 20, 4)),
        a$highest <= 100,
        all(a$trials$students == 100)
      )
    },
    "Uneven dropout biases the simple comparison" = function() {
      p <- design_planning(toy(3000), s)
      even <- design_simulate(p, 600, 3, 0, FALSE, s, 150, 4)$trials
      uneven <- design_simulate(p, 600, 3, 0, TRUE, s, 150, 4)$trials
      m <- function(z) mean(z$estimate[z$design == "ancova"])
      stopifnot(abs(m(even) - 3) < .5, m(uneven) < m(even) - .5)
    },
    "The example trial's robust interval belongs to the support effect" = function() {
      p <- design_planning(toy(3000), s)
      m <- p$designs[3, ]
      e <- design_example(
        list(planning = p, chosen = c(as.list(m), effect = 3, randomised = 400)),
        s
      )
      w <- unname(diff(e$robust))
      stopifnot(
        abs(w / (e$chosen$high - e$chosen$low) - 1) < .15,
        abs(mean(e$robust) - e$chosen$estimate) < 1e-6
      )
    },
    "Alert-policy link reproduces a hand-worked example" = function() {
      score <- c(48, 40, 30, 70, 90, 45)
      p <- c(.6, .55, .05, .2, .02, .2) # At +5 marks: 48 and 45 pass when alerted; 40 still fails; 30 is never alerted.
      z <- design_link(score, p, c(formula = .13, usual = .5), c(0, 5), 100, 15, 50, 100)
      get <- function(k, e) z$cost_per_1000[z$policy == k & z$effect == e]
      design_close(
        c(get("formula", 0), get("usual", 0), get("none", 0)),
        1000 * c(415, 400, 400) / 6
      )
      design_close(
        c(get("formula", 5), get("usual", 5), get("none", 5)),
        1000 * c(215, 300, 400) / 6
      )
      stopifnot(
        design_break_even(c(0, 1, 2, 3), c(5, 3, 1, 0), c(4, 4, 1, 1)) == 1,
        is.na(design_break_even(0:1, c(5, 5), c(4, 4))),
        design_break_even(0:3, c(3, 5, 1, 0), c(4, 4, 4, 4)) == 2
      )
    },
    "Design modules install nothing and never write to the source data" = function() {
      code <- unlist(
        lapply(
          c("12_experimental_design.R", "experiment_reporting.R", "experiment_pipeline.R"),
          function(f) readLines(file.path(root, "R", f), warn = FALSE)
        )
      )
      stopifnot(
        !any(grepl("install[.]packages|setwd\\(|student_exam_performance[.]csv.*write", code))
      )
    }
  )
}

design_result_cases <- function(root, result, data, config) {
  s <- config$settings
  read <- function(f) {
    utils::read.csv(file.path(root, "outputs/experiment", f), stringsAsFactors = FALSE)
  }
  text <- function(f) {
    paste(readLines(file.path(root, f), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  }
  list(
    "Planning uses the 28,173 training records and nothing else" = function() {
      split <- utils::read.csv(
        file.path(root, "outputs/models/split_manifest.csv"),
        stringsAsFactors = FALSE
      )
      id <- data$training$student_id
      stopifnot(
        length(id) == 28173L,
        all(split$partition[match(id, split$student_id)] == "train"),
        result$planning$n == 28173L
      )
    },
    "Every sample size reaches its power and one student fewer does not" = function() {
      z <- read("sample_sizes.csv")
      f <- function(n) mapply(design_power, n, z$effect, z$residual_sd, z$parameters, s$alpha)
      stopifnot(
        nrow(z) == 40L,
        all(f(z$per_group) >= z$power),
        all(f(z$per_group - 1) < z$power),
        all(z$randomised >= z$analysed / (1 - s$dropout_share)),
        all(z$analysed == 2 * z$per_group)
      )
      crd <- z[z$design == "crd", ]
      design_close(
        crd$per_group,
        mapply(
          function(e, sd, p) ceiling(stats::power.t.test(delta = e, sd = sd, power = p)$n),
          crd$effect,
          crd$residual_sd,
          crd$power
        )
      )
    },
    "The recommended design follows the frozen 5% rule" = function() {
      z <- read("sample_sizes.csv")
      z <- z[z$effect == s$planning_effect_marks & z$power == s$power_main, ]
      n <- z$analysed[match(c("crd", "rcbd", "ancova"), z$design)]
      stopifnot(
        result$chosen$design == design_choose(c("crd", "rcbd", "ancova"), n, s$simplicity_margin),
        result$chosen$analysed == z$analysed[z$design == result$chosen$design]
      )
    },
    "Simulation meets the limits fixed in advance" = function() {
      z <- read("simulation.csv")
      k <- result$chosen$design
      none <- z[z$scenario == "no_effect", ]
      main <- z[z$scenario == "planned_effect", ]
      stopifnot(
        all(z$trials == s$simulation_trials),
        all(none$rejected <= s$simulation_alpha_limit),
        all(abs(main$rejected - main$formula_power) <= s$simulation_power_tolerance),
        k %in% main$design
      )
    },
    "With no gain, or a gain that lifts everyone, the link matches the Phase 9 costs" = function() {
      p <- utils::read.csv(
        file.path(root, "outputs/decision/primary_policies.csv"),
        stringsAsFactors = FALSE
      )
      p <- p[p$source == "bayes", ]
      get <- function(k, column) p[p$policy == k, column]
      z <- design_link(
        data$link$exam_score, data$link$probability, c(formula = 15 / 115, usual = .5), c(0, 100),
        100, 15, 50, 100
      )
      v <- function(k, e) z$cost_per_1000[z$policy == k & z$effect == e]
      design_close(
        c(v("formula", 100), v("usual", 100), v("none", 0)),
        c(
          get("analytic", "cost_per_1000"), get("default_050", "cost_per_1000"),
          get("alert_none", "cost_per_1000")
        ),
        1e-6
      )
      design_close(
        v("formula", 0),
        1000 * (100 * get("analytic", "failing") + 15 * get("analytic", "false_alerts")) / 18173,
        1e-6
      )
    },
    "The example allocation list is balanced and uses made-up student numbers" = function() {
      a <- read("example_allocation_SIMULATED.csv")
      t <- table(a$block, a$group)
      stopifnot(
        all(abs(t[, 1] - t[, 2]) <= 3), !any(grepl("^STU_", a$id)), !anyDuplicated(a$id),
        nrow(a) == result$chosen$randomised, all(a$simulated)
      )
    },
    "Reports say no trial was run and mark simulated results" = function() {
      r <- text("reports/experiment_design_report.md")
      p <- text("reports/trial_protocol.md")
      for (x in list(r, p)) {
        stopifnot(
          grepl("No trial has been run", x),
          grepl("synthetic", x, ignore.case = TRUE),
          !grepl("\\bNA\\b|NaN|\\bInf\\b|-0[.]0+\\b", x),
          grepl(format(result$chosen$randomised, big.mark = ","), x, fixed = TRUE)
        )
      }
      say <- design_link_sentence(design_facts(result, s))
      stopifnot(grepl(say, r, fixed = TRUE), grepl("must not decide", p), grepl("stand-in", r))
      stopifnot(grepl("SIMULATED", r), grepl("PROPOSAL", p))
      for (word in c(
          "consent", "dropout", "Primary outcome", "ANCOVA", "week 8", "CONSORT 2025", "Eligib"
        )) {
        stopifnot(grepl(word, p, ignore.case = TRUE))
      }
    },
    "Protocol files still match their frozen hashes" = function() {
      stopifnot(identical(design_config(root)$settings, s))
    }
  )
}
