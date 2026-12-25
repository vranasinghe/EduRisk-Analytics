# Planning a randomised trial of practice-test support. Sample sizes, randomisation, planned
# analysis and simulated trials. No trial has been run; every generated outcome is simulated.
DESIGN_LEVELS <- c("Low", "Middle", "High")

# Read the frozen settings; stop if the protocol or settings changed after freezing.
design_config <- function(root) {
  freeze <- utils::read.csv(
    file.path(root, "outputs/experiment/protocol_freeze.csv"),
    stringsAsFactors = FALSE
  )
  if (!identical(unname(tools::md5sum(file.path(root, freeze$path))), freeze$md5)) {
    stop("Phase 10 protocol or settings changed after it was frozen", call. = FALSE)
  }
  z <- utils::read.csv(
    file.path(root, "config/phase10_design_settings.csv"),
    stringsAsFactors = FALSE,
    colClasses = "character"
  )
  value <- stats::setNames(strsplit(z$value, "|", fixed = TRUE), z$key)
  list(settings = lapply(value[names(value) != "version"], as.numeric), frozen = freeze$md5)
}

# ---- Planning inputs --------------------------------------------------------------------------
design_block <- function(score, cuts) cut(score, c(-Inf, cuts, Inf), labels = DESIGN_LEVELS)

# Spread of marks left over after each design's model, estimated from observational records.
design_planning <- function(d, s) {
  stopifnot(!anyNA(d[c("exam_score", "previous_exam_score", "exam_difficulty")]))
  cuts <- unname(stats::quantile(d$previous_exam_score, seq_len(s$blocks - 1) / s$blocks))
  z <- data.frame(
    score = d$exam_score,
    previous = d$previous_exam_score,
    block = design_block(d$previous_exam_score, cuts),
    difficulty = factor(d$exam_difficulty)
  )
  # The treatment effect is one more coefficient than these models have.
  models <- list(
    crd = score ~ 1,
    rcbd = score ~ block,
    ancova = score ~ block + previous,
    ancova_difficulty = score ~ block + previous + difficulty
  )
  fits <- lapply(models, stats::lm, data = z)
  total <- stats::var(z$score)
  list(
    n = nrow(z),
    mean = mean(z$score),
    sd = sqrt(total),
    correlation = stats::cor(z$score, z$previous),
    cuts = cuts,
    failing = mean(z$score < s$pass_mark),
    records = z,
    blocks = data.frame(
      block = DESIGN_LEVELS,
      students = as.numeric(table(z$block)),
      mean = as.numeric(tapply(z$score, z$block, mean)),
      failing = as.numeric(tapply(z$score < s$pass_mark, z$block, mean))
    ),
    designs = data.frame(
      design = names(models),
      residual_sd = vapply(fits, stats::sigma, 0),
      parameters = vapply(fits, function(f) length(stats::coef(f)), 0) + 1,
      explained = 1 - vapply(fits, stats::sigma, 0)^2 / total,
      row.names = NULL
    )
  )
}

# ---- Power and sample size --------------------------------------------------------------------
design_check <- function(effect, sd) {
  if (!is.finite(effect) || effect <= 0) stop("The effect must be a positive number", call. = FALSE)
  if (!is.finite(sd) || sd <= 0) stop("The SD must be positive", call. = FALSE)
}

design_two_sided <- function(ncp, df, alpha) {
  q <- stats::qt(1 - alpha / 2, df)
  stats::pt(q, df, ncp, lower.tail = FALSE) + stats::pt(-q, df, ncp)
}

# Power of a two-sided test of support against control with n students per group.
design_power <- function(n, effect, sd, parameters, alpha) {
  design_two_sided(effect / (sd * sqrt(2 / n)), 2 * n - parameters, alpha)
}

# Smallest whole number reaching the wanted power, by doubling and then halving the interval.
design_smallest <- function(power_at, power, from) {
  high <- from
  while (power_at(high) < power) high <- 2 * high
  low <- max(from - 1, high %/% 2)
  while (high - low > 1) {
    middle <- (low + high) %/% 2
    if (power_at(middle) >= power) high <- middle else low <- middle
  }
  high
}

design_size <- function(effect, sd, parameters, power, alpha) {
  design_check(effect, sd)
  design_smallest(
    function(n) design_power(n, effect, sd, parameters, alpha),
    power,
    ceiling(parameters / 2) + 1
  )
}

design_detectable <- function(n, sd, parameters, power, alpha) {
  stats::uniroot(
    function(e) design_power(n, e, sd, parameters, alpha) - power,
    c(1e-6, 20 * sd),
    tol = 1e-9
  )$root
}

design_share <- function(x) {
  if (any(!is.finite(x) | x < 0 | x >= 1)) {
    stop("A share must be at least 0 and below 1", call. = FALSE)
  }
  x
}

design_inflate <- function(n, loss) ceiling(n / (1 - design_share(loss)) - 1e-9)
design_shared <- function(effect, share) effect * (1 - design_share(share))

# Whole tutorial groups randomised: k groups of m students in each arm, t test on group means.
design_cluster_power <- function(k, effect, sd, m, icc, alpha) {
  design_two_sided(effect / (sd * sqrt(2 * (1 + (m - 1) * icc) / (k * m))), 2 * k - 2, alpha)
}

design_cluster_size <- function(effect, sd, m, icc, power, alpha) {
  design_check(effect, sd)
  design_smallest(function(k) design_cluster_power(k, effect, sd, m, icc, alpha), power, 2)
}

# Move to the next, more complex design only if it needs at least `margin` fewer students than the
# one kept so far.
design_choose <- function(design, students, margin) {
  kept <- 1L
  for (i in seq_along(design)[-1]) {
    if (students[i] <= (1 - margin) * students[kept] + 1e-9) kept <- i
  }
  design[kept]
}

design_sizes <- function(planning, s) {
  grid <- expand.grid(
    design = planning$designs$design,
    effect = s$effects_marks,
    power = c(s$power_main, s$power_high),
    stringsAsFactors = FALSE
  )
  z <- merge(grid, planning$designs, by = "design", sort = FALSE)
  z <- z[order(z$power, z$effect, match(z$design, planning$designs$design)), ]
  rownames(z) <- NULL
  z$per_group <- mapply(design_size, z$effect, z$residual_sd, z$parameters, z$power, s$alpha)
  z$analysed <- 2 * z$per_group
  z$randomised <- 2 * ceiling(design_inflate(z$analysed, s$dropout_share) / 2)
  z$invited <- design_inflate(z$randomised, 1 - s$consent_share)
  z
}

# What sharing of materials, or randomising tutorial groups instead, does to the chosen design.
design_adjustments <- function(chosen, s) {
  size <- function(e) {
    2 * design_size(e, chosen$residual_sd, chosen$parameters, s$power_main, s$alpha)
  }
  sharing <- do.call(rbind, lapply(s$contamination_shares, function(c) {
    data.frame(
      kind = "sharing",
      value = c,
      effect = design_shared(chosen$effect, c),
      analysed = size(design_shared(chosen$effect, c)),
      power_if_ignored = design_power(
        chosen$per_group, design_shared(chosen$effect, c), chosen$residual_sd, chosen$parameters,
        s$alpha
      ),
      tutorial_groups = 0
    )
  }))
  groups <- do.call(rbind, lapply(s$cluster_icc, function(r) {
    k <- design_cluster_size(
      chosen$effect, chosen$residual_sd, s$cluster_size, r, s$power_main, s$alpha
    )
    data.frame(
      kind = "tutorial_groups",
      value = r,
      effect = chosen$effect,
      analysed = 2 * k * s$cluster_size,
      power_if_ignored = design_cluster_power(
        chosen$per_group / s$cluster_size, chosen$effect, chosen$residual_sd, s$cluster_size, r,
        s$alpha
      ),
      tutorial_groups = 2 * k
    )
  }))
  z <- rbind(sharing, groups)
  z$randomised <- ifelse(
    z$kind == "sharing",
    2 * ceiling(design_inflate(z$analysed, s$dropout_share) / 2),
    2 * s$cluster_size * ceiling(z$tutorial_groups / 2 / (1 - s$dropout_share) - 1e-9)
  )
  z
}

# Failing the exam as the outcome, if every supported student gains the same number of marks.
design_failures <- function(planning, chosen, s) {
  y <- planning$records$score
  p <- c(mean(y < s$pass_mark), mean(pmin(s$maximum_mark, y + chosen$effect) < s$pass_mark))
  data.frame(
    effect = chosen$effect,
    failing_control = p[1],
    failing_support = p[2],
    power_at_planned_size = stats::power.prop.test(
      n = chosen$per_group,
      p1 = p[1],
      p2 = p[2],
      sig.level = s$alpha
    )$power,
    analysed = 2 *
      ceiling(
        stats::power.prop.test(p1 = p[1], p2 = p[2], power = s$power_main, sig.level = s$alpha)$n
      ),
    detectable_in_one_block = design_detectable(
      chosen$per_group / s$blocks, chosen$residual_sd, 3, s$power_main, s$alpha
    )
  )
}

# ---- Randomisation and planned analysis -------------------------------------------------------

# Permuted blocks of random size inside each stratum; 1 = support first, 0 = support later.
design_allocate <- function(block, sizes) {
  group <- integer(length(block))
  for (i in split(seq_along(block), as.character(block))) {
    n <- length(i)
    size <- sizes[sample.int(length(sizes), ceiling(n / min(sizes)), replace = TRUE)]
    size <- size[seq_len(which(cumsum(size) >= n)[1])]
    group[i] <- unlist(lapply(size, function(b) rep(0:1, b / 2)[sample.int(b)]))[seq_len(n)]
  }
  group
}

design_randomise <- function(id, block, seed, sizes) {
  if (anyNA(id) || anyDuplicated(id)) {
    stop("Student numbers must be present and unique", call. = FALSE)
  }
  if (length(block) != length(id) || anyNA(block)) {
    stop("Every student needs a block before randomisation", call. = FALSE)
  }
  data.frame(
    id = id,
    block = block,
    group = ifelse(
      inf_seed(seed, function() design_allocate(block, sizes)) == 1L,
      "Support first",
      "Support later"
    )
  )
}

design_matrices <- function(support, block, previous) {
  b <- cbind(middle = as.numeric(block == "Middle"), high = as.numeric(block == "High"))
  X <- cbind(intercept = 1, support = support, b, previous = previous - mean(previous))
  list(crd = X[, 1:2], rcbd = X[, 1:4], ancova = X)
}

design_effect <- function(X, y) {
  f <- stats::.lm.fit(X, y)
  df <- length(y) - ncol(X)
  V <- chol2inv(f$qr[seq_len(ncol(X)), , drop = FALSE])
  c(estimate = f$coefficients[2], se = sqrt(sum(f$residuals^2) / df * V[2, 2]), df = df)
}

# Difference in marks, support first minus support later, under each design's planned model.
design_analyse <- function(x, alpha) {
  z <- lapply(design_matrices(x$support, x$block, x$previous), design_effect, y = x$score)
  e <- do.call(rbind, z)
  q <- stats::qt(1 - alpha / 2, e[, "df"])
  data.frame(
    design = names(z),
    estimate = e[, "estimate"],
    se = e[, "se"],
    low = e[, "estimate"] - q * e[, "se"],
    high = e[, "estimate"] + q * e[, "se"],
    p = 2 * stats::pt(-abs(e[, "estimate"] / e[, "se"]), e[, "df"]),
    row.names = NULL
  )
}

design_verdict <- function(low, high, worthwhile) {
  if (low > 0) {
    "support raises marks"
  } else if (high < 0) {
    "support lowers marks"
  } else if (high < worthwhile) {
    "an effect worth having is unlikely"
  } else {
    "not settled"
  }
}

# ---- Simulated trials -------------------------------------------------------------------------

# One simulated trial with `students` analysed. uneven: more leave, and in the control group mostly
# those who fail.
design_draw <- function(records, students, effect, shared, uneven, s, blocked) {
  n <- if (uneven) round(students / (1 - s$dropout_share)) else students
  x <- records[sample.int(nrow(records), n, replace = TRUE), c("score", "previous", "block")]
  x$support <- if (blocked) {
    design_allocate(x$block, s$block_sizes)
  } else {
    sample(rep(0:1, length.out = n))
  }
  fails <- x$score < s$pass_mark
  helped <- x$support == 1L | stats::runif(n) < shared
  x$score <- pmin(s$maximum_mark, x$score + effect * helped)
  if (uneven) {
    other <- (s$dropout_share - s$uneven_dropout_failing * mean(records$score < s$pass_mark)) /
      mean(records$score >= s$pass_mark)
    leaves <- stats::runif(n) <
      ifelse(x$support == 1L, s$dropout_share, ifelse(fails, s$uneven_dropout_failing, other))
    x <- x[!leaves, ]
  }
  x
}

design_simulate <- function(planning, students, effect, shared, uneven, s, trials, seed) {
  inf_seed(seed, function() {
    records <- planning$records
    highest <- 0
    z <- lapply(seq_len(trials), function(i) {
      a <- design_draw(records, students, effect, shared, uneven, s, FALSE)
      b <- design_draw(records, students, effect, shared, uneven, s, TRUE)
      highest <<- max(highest, a$score, b$score)
      simple <- design_analyse(a, s$alpha)[1, ]
      simple$students <- nrow(a)
      blocked <- design_analyse(b, s$alpha)[2:3, ]
      blocked$students <- nrow(b)
      rbind(simple, blocked)
    })
    list(trials = do.call(rbind, z), highest = highest)
  })
}

# Each scenario has its own seed, so `map` may run them one after another or at the same time with
# the same result.
design_scenarios <- function(planning, chosen, s, map = lapply) {
  n <- chosen$analysed
  e <- chosen$effect
  runs <- list(
    no_effect = list(0, 0, FALSE),
    planned_effect = list(e, 0, FALSE),
    sharing = list(e, s$simulation_contamination, FALSE),
    uneven_dropout = list(e, 0, TRUE)
  )
  do.call(rbind, map(seq_along(runs), function(i) {
    r <- runs[[i]]
    t <- design_simulate(
      planning, n, r[[1]], r[[2]], r[[3]], s, s$simulation_trials, s$simulation_seed + i
    )$trials
    do.call(rbind, lapply(c("crd", "rcbd", "ancova"), function(k) {
      x <- t[t$design == k, ]
      m <- planning$designs[planning$designs$design == k, ]
      data.frame(
        scenario = names(runs)[i],
        design = k,
        students = n,
        true_effect = r[[1]],
        trials = nrow(x),
        mean_estimate = mean(x$estimate),
        rejected = mean(x$p < s$alpha),
        interval_covers = mean(x$low <= r[[1]] & x$high >= r[[1]]),
        formula_power = design_two_sided(
          design_shared(r[[1]], r[[2]]) / (m$residual_sd * sqrt(4 / n)),
          n - m$parameters,
          s$alpha
        )
      )
    }))
  }))
}

# ---- Link to the alert policy -----------------------------------------------------------------

# Cost per 1,000 students if every alerted student gains `effect` marks. An alert to a student who
# passes anyway costs `false`.
design_link <- function(score, p, cutoffs, effects, missed, false, pass_mark, maximum_mark) {
  passes <- score >= pass_mark
  do.call(rbind, lapply(effects, function(e) {
    do.call(rbind, lapply(c(names(cutoffs), "none"), function(k) {
      alert <- if (k == "none") rep(FALSE, length(p)) else p >= cutoffs[[k]]
      still <- pmin(maximum_mark, score + e * alert) < pass_mark
      data.frame(
        policy = k,
        effect = e,
        alerts = sum(alert),
        alerted_failing = sum(alert & !passes),
        now_pass = sum(alert & !passes & !still),
        still_fail = sum(still),
        cost_per_1000 = 1000 * (missed * sum(still) + false * sum(alert & passes)) / length(p)
      )
    }))
  }))
}

# Smallest effect from which the first cost stays at or below the second.
design_break_even <- function(effect, cost, other) {
  above <- which(cost > other + 1e-9)
  i <- if (length(above)) max(above) + 1L else 1L
  if (i > length(effect)) NA_real_ else effect[i]
}
