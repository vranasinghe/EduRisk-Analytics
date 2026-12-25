# Test cases for the cost-policy module. Fixtures use hand-worked numbers; result cases check saved
# outputs.
decision_close <- function(a, b, tolerance = 1e-9) {
  stopifnot(length(a) == length(b), all(abs(unname(a) - unname(b)) <= tolerance))
}

decision_fails <- function(expr, pattern) {
  m <- tryCatch({
    force(expr)
    ""
  }, error = conditionMessage)
  stopifnot(grepl(pattern, m))
}

decision_fixture_cases <- function(root, config) {
  s <- config$settings
  y <- c(1, 1, 1, 0, 0, 0, 0, 0, 0, 0)
  p <- c(.9, .6, .1, .8, .2, .13, .05, .04, .03, .02)
  list(
    "Formula cut-off is 15/115 and matches the pass-probability form" = function() {
      decision_close(decision_cutoff(100, 15), 0.130434782608696, 1e-12)
      decision_close(1 - decision_cutoff(100, 15), 100 / 115, 1e-12)
      decision_close(decision_cutoff(100, 15, effectiveness = .5), 15 / 65)
      decision_close(decision_cutoff(100, 15, every_alert = TRUE), .15)
      decision_close(decision_cutoff(15, 15), .5)
    },
    "At the cut-off both actions cost the same, and an alert is given" = function() {
      cut <- decision_cutoff(100, 15)
      decision_close(cut * 100, (1 - cut) * 15, 1e-12)
      stopifnot(decision_alert(cut, cut, 1, "a"), !decision_alert(cut - 1e-9, cut, 1, "a"))
    },
    "Invalid costs, probabilities and effectiveness are refused" = function() {
      decision_fails(decision_cutoff(0, 15), "positive")
      decision_fails(decision_cutoff(100, -1), "positive")
      decision_fails(decision_cutoff(100, NA), "positive")
      decision_fails(decision_cutoff(100, 15, effectiveness = 0), "ffectiveness")
      decision_fails(decision_alert(c(.2, 1.1), .5, 1, 1:2), "between 0 and 1")
      decision_fails(decision_alert(c(.2, NA), .5, 1, 1:2), "between 0 and 1")
    },
    "Event is Fail: a missed failure costs 100 and an unnecessary alert 15" = function() {
      stopifnot(
        identical(
          decision_loss(c("Fail", "Fail", "Pass", "Pass"), c(FALSE, TRUE, FALSE, TRUE), 100, 15),
          c(100, 0, 0, 15)
        )
      )
      stopifnot(
        identical(decision_loss(c(1, 0), c(TRUE, TRUE), 100, 15, effectiveness = .75), c(25, 15)),
        identical(decision_loss(c(1, 0), c(TRUE, TRUE), 100, 15, every_alert = TRUE), c(15, 15))
      )
    },
    "Policy summary matches a hand count" = function() {
      z <- decision_summary(y, p >= .5, 100, 15)
      stopifnot(
        z$students == 10, z$failing == 3, z$alerts == 3, z$caught == 2, z$missed_failures == 1,
        z$false_alerts == 1, z$total_cost == 115
      )
      decision_close(c(z$recall, z$precision, z$cost_per_1000), c(2 / 3, 2 / 3, 11500))
    },
    "Capacity takes the highest risks, never below the cut-off, with a fixed tie order" = function() {
      stopifnot(
        identical(which(decision_alert(p, 0, .3, seq_along(p))), c(1L, 2L, 4L)),
        identical(which(decision_alert(p, .7, .3, seq_along(p))), c(1L, 4L))
      )
      stopifnot(
        identical(which(decision_alert(c(.5, .5, .5, .1), 0, .5, c("c", "a", "b", "d"))), c(2L, 3L)),
        sum(decision_alert(p, 0, .39, seq_along(p))) == 3L
      )
    },
    "Grid search equals a direct search and prefers the lower cut-off on ties" = function() {
      z <- decision_select(y, p, s)
      cost <- vapply(z$grid$cutoff, function(t) sum(decision_loss(y, p >= t, 100, 15)), 0)
      youden <- vapply(z$grid$cutoff, function(t) mean(p[y == 1] >= t) + mean(p[y == 0] < t) - 1, 0)
      decision_close(z$grid$total_cost, cost)
      decision_close(z$grid$youden, youden, 1e-12)
      stopifnot(nrow(z$grid) == 99L)
      stopifnot(
        z$chosen[["min_cost"]] == z$grid$cutoff[which(cost == min(cost))[1]],
        z$chosen[["youden"]] == z$grid$cutoff[which(youden > max(youden) - 1e-12)[1]]
      )
    },
    "Cut-off selection sees validation only" = function() {
      stopifnot(identical(names(formals(decision_select)), c("actual", "p", "s")))
      text <- readLines(file.path(root, "R/11_decision_theory.R"))
      stopifnot(
        !any(
          grepl("test_predictions|test_vault|test_evaluation|read[.]csv\\(.*outputs/models", text)
        )
      )
    },
    "With perfect calibration the formula cut-off is the cheapest" = function() {
      z <- p4_seed(5, function() {
        q <- stats::rbeta(2e5, .8, 2.5)
        list(p = q, y = stats::rbinom(2e5, 1, q))
      })
      cost <- function(t) mean(decision_loss(z$y, z$p >= t, 100, 15))
      stopifnot(cost(15 / 115) < min(cost(.5), cost(.3), cost(.05)))
      stopifnot(abs(decision_select(z$y, z$p, s)$chosen[["min_cost"]] - 15 / 115) <= .03)
    },
    "Posterior expected loss gives the same alerts as the posterior mean" = function() {
      draws <- p4_seed(6, function() {
        matrix(
          stats::plogis(
            stats::rnorm(
              400 * 300,
              rep(stats::qnorm(stats::ppoints(300)) * 1.5 - 1.5, each = 400),
              .8
            )
          ),
          400
        )
      })
      stopifnot(
        identical(decision_posterior_action(draws, 100, 15), colMeans(draws) >= 15 / 115),
        any(decision_posterior_action(draws, 100, 15)),
        !all(decision_posterior_action(draws, 100, 15))
      )
    },
    "Comparison rule needs both the 2% margin and an interval that excludes zero" = function() {
      b <- rep(c(100, 0), 2000)
      less <- b
      less[1:400] <- 0
      slight <- b
      slight[1] <- 0
      run <- function(a) decision_compare(a, b, s)
      stopifnot(
        run(less)$verdict == "lower cost",
        run(slight)$verdict == "no clear difference",
        run(b + 5)$verdict == "higher cost",
        run(b)$difference_per_1000 == 0
      )
      noisy <- p4_seed(7, function() {
        z <- b
        i <- sample(4000, 60)
        z[i] <- ifelse(z[i] == 100, 0, 90)
        z
      })
      decision_close(run(noisy)$difference_per_1000, 1000 * mean(noisy - b), 1e-9)
    },
    "Bootstrap repeats exactly and covers the estimate" = function() {
      a <- decision_bootstrap(cbind(x = y * 100), y, cbind(x = p >= .5), s)
      b <- decision_bootstrap(cbind(x = y * 100), y, cbind(x = p >= .5), s)
      stopifnot(
        identical(a, b), a$cost_low <= 30000, a$cost_high >= 30000, a$recall_low <= 2 / 3,
        a$recall_high >= 2 / 3
      )
    },
    "Risk bands split at the cut-off and count every student once" = function() {
      z <- decision_bands(y, p, s)
      stopifnot(
        sum(z$students) == 10, (15 / 115) %in% z$from, nrow(z) == 7L, z$failing[z$from == .5] == 2
      )
      decision_close(z$observed[z$from == .5], 2 / 3)
      w <- decision_wilson(2, 3, .95)
      decision_close(w, c(0.207655, 0.938510), 1e-5)
    },
    "Locked cut-offs cannot change once written" = function() {
      dir <- file.path(tempdir(), "decision_lock")
      unlink(dir, recursive = TRUE)
      dir.create(dir)
      z <- data.frame(source = "bayes", policy = "min_cost", cutoff = .12)
      first <- decision_lock(z, dir)
      stopifnot(identical(decision_lock(z, dir)$locked_utc, first$locked_utc))
      z$cutoff <- .13
      decision_fails(decision_lock(z, dir), "locked")
    },
    "Re-used test is scored once and then read back" = function() {
      dir <- file.path(tempdir(), "decision_once")
      unlink(dir, recursive = TRUE)
      dir.create(dir)
      calls <- 0
      score <- function() {
        calls <<- calls + 1
        data.frame(policy = "analytic", total_cost = 5)
      }
      a <- decision_once(dir, "hash1", score)
      b <- decision_once(dir, "hash1", score)
      stopifnot(calls == 1, identical(a$total_cost, b$total_cost))
      decision_fails(decision_once(dir, "hash2", score), "cut-offs")
    },
    "Report says when 0.130 loses to another policy" = function() {
      z <- data.frame(
        kind = c("missed_cost", "missed_cost", "effectiveness"),
        value = c(30, 500, .25),
        cutoff = .1,
        cost_matching = 1,
        cost_kept = c(5, 9, 7),
        cost_default = c(4, 20, 6),
        cost_alert_all = c(9, 8, 9)
      )
      x <- decision_reversal_sentence(z)
      stopifnot(
        grepl("missed failure costs 30", x),
        grepl("prevents only 25%", x),
        grepl("alerting everyone cost less .* costs 500", x)
      )
      z$cost_default <- 50
      z$cost_alert_all <- 50
      stopifnot(
        grepl("under every assumption tested", decision_reversal_sentence(z)),
        decision_units(-4843.2) == "-4,843",
        decision_units(-.3) == "0"
      )
    },
    "Phase 9 modules fit no models, set no directories and install nothing" = function() {
      text <- unlist(
        lapply(
          file.path(
            root,
            "R",
            c("11_decision_theory.R", "decision_reporting.R", "decision_pipeline.R")
          ),
          readLines
        )
      )
      stopifnot(
        !any(
          grepl("setwd\\(|install[.]packages\\(|test_vault|stan_glm\\(|(^|[^_.a-z])glm\\(", text)
        )
      )
    }
  )
}

decision_result_cases <- function(root, result, data, config) {
  s <- config$settings
  read <- function(f) {
    utils::read.csv(file.path(root, "outputs/decision", f), stringsAsFactors = FALSE)
  }
  text <- function(f) {
    paste(readLines(file.path(root, f), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  }
  list(
    "Primary set is the 18,173 unused training records and overlaps nothing" = function() {
      a <- data$bayes$evaluation
      v <- data$bayes$validation
      used <- utils::read.csv(file.path(root, "outputs/bayesian/sample_ids.csv"))$student_id
      split <- utils::read.csv(
        file.path(root, "outputs/models/split_manifest.csv"),
        stringsAsFactors = FALSE
      )
      stopifnot(
        nrow(a) == 18173L,
        nrow(v) == 6036L,
        !any(a$student_id %in% c(v$student_id, used)),
        all(split$partition[match(a$student_id, split$student_id)] == "train"),
        all(split$partition[match(v$student_id, split$student_id)] == "validation")
      )
      stopifnot(
        identical(data$classical$evaluation$student_id, a$student_id),
        identical(data$classical$evaluation$actual, a$actual)
      )
    },
    "Cut-offs were locked before scoring and match the saved file" = function() {
      z <- read("policies.csv")
      lock <- read("policy_lock.csv")
      stopifnot(
        identical(unname(tools::md5sum(file.path(root, "outputs/decision/policies.csv"))), lock$md5)
      )
      receipt <- read("reused_test_receipt.csv")
      stopifnot(receipt$policy_md5 == lock$md5, receipt$scored_utc >= lock$locked_utc)
      decision_close(z$cutoff[z$policy == "analytic"], rep(15 / 115, 3), 1e-9)
      stopifnot(all(z$cutoff[z$policy == "default_050"] == .5))
    },
    "Every policy row balances and its cost is 100 x missed + 15 x false alerts" = function() {
      z <- rbind(
        read("primary_policies.csv")[, names(read("reused_test_policies.csv"))],
        read("reused_test_policies.csv")
      )
      decision_close(z$total_cost, 100 * z$missed_failures + 15 * z$false_alerts, 1e-6)
      stopifnot(
        all(z$caught + z$missed_failures == z$failing),
        all(z$caught + z$false_alerts == z$alerts),
        all(z$cost_low <= z$cost_per_1000 & z$cost_per_1000 <= z$cost_high)
      )
    },
    "Default policy on the re-used test matches the published Phase 4 counts" = function() {
      z <- read("reused_test_policies.csv")
      z <- z[z$policy == "default_050", ]
      p4 <- utils::read.csv(file.path(root, "outputs/models/test_classification.csv"))
      p4 <- p4[p4$configuration == "selected", ]
      stopifnot(
        z$missed_failures == p4$fn, z$false_alerts == p4$fp, z$caught == p4$tp, z$students == 6039
      )
    },
    "Bayesian policy uses posterior draws correctly on real records" = function() {
      fit <- readRDS(file.path(root, "outputs/bayesian/fits/full_36_weak.rds"))
      m <- readRDS(file.path(root, "outputs/bayesian/models.rds"))
      i <- seq(1, 18173, by = 60)
      X <- bayes_matrix(m$recipes$full_36, data$unused[i, ])
      d <- fit$draws
      B <- matrix(d, ncol = dim(d)[3])
      p <- stats::plogis(B %*% t(cbind(1, X)))
      mean_p <- data$bayes$evaluation$probability[i]
      stopifnot(identical(dimnames(d)[[3]][-1], colnames(X)))
      decision_close(colMeans(p), mean_p, 1e-8)
      stopifnot(identical(unname(decision_posterior_action(p, 100, 15)), mean_p >= 15 / 115))
    },
    "Capacity policies never exceed their limit" = function() {
      z <- read("primary_policies.csv")
      z <- z[z$capacity < 1, ]
      stopifnot(nrow(z) > 0, all(z$alerts <= floor(z$capacity * z$students)))
    },
    "Sensitivity tables use the matching formula cut-offs" = function() {
      z <- read("sensitivity.csv")
      a <- z[z$kind == "missed_cost", ]
      decision_close(a$cutoff, 15 / (15 + a$value), 1e-9)
      b <- z[z$kind == "effectiveness", ]
      decision_close(b$cutoff, 15 / (15 + 100 * b$value), 1e-9)
      base <- result$primary$policies
      base <- base[base$source == "bayes" & base$policy == "analytic", "cost_per_1000"]
      decision_close(
        c(a$cost_matching[a$value == 100], b$cost_matching[b$value == 1]),
        rep(base, 2),
        1e-6
      )
    },
    "Report states scope, simulated costs and the re-used test set" = function() {
      r <- text("reports/cost_policy_report.md")
      for (x in list(r)) {
        stopifnot(
          grepl("synthetic", x, ignore.case = TRUE),
          grepl("SIMULATED ASSUMPTIONS", x),
          !grepl("\\bNA\\b|NaN|\\bInf\\b|-0[.]0+\\b", x),
          !grepl("[$][0-9.,]+ saved", x)
        )
      }
      say <- decision_reversal_sentence(result$sensitivity)
      stopifnot(grepl(say, r, fixed = TRUE))
      stopifnot(grepl("not a fresh test", r), grepl("No student in these data was ever alerted", r))
      for (v in result$primary$comparisons$verdict) stopifnot(grepl(v, r, fixed = TRUE))
      z <- result$primary$policies
      z <- z[z$source == "bayes" & z$policy == "analytic", ]
      stopifnot(
        grepl(format(z$missed_failures, big.mark = ","), r, fixed = TRUE),
        grepl(sprintf("%.1f%%", 100 * z$recall), r, fixed = TRUE)
      )
    },
    "Protocol files still match their frozen hashes" = function() {
      stopifnot(identical(decision_config(root)$settings, s))
    }
  )
}
