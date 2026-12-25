p4_seed <- function(seed, fun) inf_seed(seed, fun)

p4_split <- function(d, seed = 42L) {
  stopifnot(!anyDuplicated(d$student_id), all(d$pass_status %in% c("Fail", "Pass")))
  partition <- rep(NA_character_, nrow(d))
  p4_seed(seed, function() {
    for (g in c("Fail", "Pass")) {
      idx <- which(d$pass_status == g)
      idx <- idx[sample.int(length(idx))]
      n <- length(idx)
      n1 <- floor(.7 * n)
      n2 <- floor(.15 * n)
      partition[idx] <- c(rep("train", n1), rep("validation", n2), rep("test", n - n1 - n2))
    }
    data.frame(
      student_id = d$student_id,
      source_row = seq_len(nrow(d)),
      partition = partition,
      seed = seed,
      synthetic = TRUE
    )
  })
}

p4_folds <- function(d, k = 5L, seed = 4301L) {
  p4_seed(seed, function() {
    fold <- integer(nrow(d))
    for (g in c("Fail", "Pass")) {
      idx <- which(d$pass_status == g)
      fold[idx] <- sample(rep(seq_len(k), length.out = length(idx)))
    }
    data.frame(student_id = d$student_id, fold = fold, seed = seed, synthetic = TRUE)
  })
}

p4_validate_predictors <- function(x, predictors) {
  if (!is.data.frame(x) || !nrow(x) || anyDuplicated(names(x)) || !setequal(names(x), predictors)) {
    stop("Exact nonempty predictor schema required; extra/missing/duplicate columns rejected")
  }
  assert_predictor_policy(predictors, TRUE)
  contract <- data_contract()
  for (n in predictors) {
    s <- contract[contract$variable == n, ]
    v <- x[[n]]
    if (s$expected_type != "character") {
      if (!is.numeric(v) || any(!is.na(v) & (!is.finite(v) | v < s$minimum | v > s$maximum)) ||
          (s$expected_type == "integer" && any(!is.na(v) & v != floor(v)))) {
        stop(paste("Invalid numerical predictor", n))
      }
    } else if ((!is.character(v) && !is.factor(v)) ||
        any(trimws(as.character(v)) %in% c("..MISSING..", "..NOVEL.."))) {
      stop(paste("Invalid/reserved categorical input", n))
    }
  }
  invisible(TRUE)
}

p4_raw_encode <- function(recipe, x) {
  p4_validate_predictors(x, recipe$predictors)
  b <- apply_preprocessor(recipe$base, x)
  out <- data.frame(row.names = seq_len(nrow(x)))
  for (n in recipe$predictors) {
    par <- recipe$base$parameters[[n]]
    if (par$kind == "numeric") {
      out[[n]] <- (b[[n]] - recipe$centres[[n]]) / recipe$scales[[n]]
      out[[paste0(n, "__missing")]] <- b[[paste0(n, "__missing")]]
    } else {
      v <- as.character(b[[n]])
      levels <- recipe$categories[[n]]
      v[v == "..NOVEL.." | !v %in% levels] <- levels[1]
      if (length(levels) > 1) {
        for (j in 2:length(levels)) out[[paste0(n, "__L", j)]] <- as.numeric(v == levels[j])
      }
      out[[paste0(n, "__novel")]] <- b[[paste0(n, "__novel")]]
    }
  }
  out
}

p4_fit_recipe <- function(x, predictors, training_ids, normalize = FALSE) {
  p4_validate_predictors(x, predictors)
  if (length(training_ids) != nrow(x) || anyNA(training_ids) || anyDuplicated(training_ids)) {
    stop("Unique training IDs must match predictor rows")
  }
  base <- fit_preprocessor(x, predictors, role = "training", scenario_approved = TRUE)
  r <- list(
    base = base,
    predictors = predictors,
    training_ids = training_ids,
    normalize = normalize,
    centres = list(),
    scales = list(),
    categories = list(),
    scenario = predictive_settings()$scenario
  )
  baked <- apply_preprocessor(base, x)
  map <- list()
  for (n in predictors) {
    if (base$parameters[[n]]$kind == "numeric") {
      r$centres[[n]] <- if (normalize) mean(baked[[n]]) else 0
      scale <- if (normalize) stats::sd(baked[[n]]) else 1
      r$scales[[n]] <- if (is.finite(scale) && scale > 0) scale else 1
      map[[n]] <- data.frame(
        column = c(n, paste0(n, "__missing")),
        variable = n,
        meaning = c(
          "Numeric in original units unless normalize=TRUE",
          "Numeric missingness indicator"
        )
      )
    } else {
      levels <- sort(unique(as.character(baked[[n]])))
      r$categories[[n]] <- levels
      cols <- if (length(levels) > 1) paste0(n, "__L", 2:length(levels)) else character()
      map[[n]] <- data.frame(
        column = c(cols, paste0(n, "__novel")),
        variable = n,
        meaning = c(
          if (length(levels) > 1) {
            paste0("Category ", levels[-1], " versus ", levels[1])
          } else {
            character()
          },
          "Novel flag; unseen values fall back to training reference"
        )
      )
    }
  }
  raw <- p4_raw_encode(r, x)
  variable <- vapply(raw, function(v) length(unique(v)) > 1L, logical(1))
  candidates <- names(raw)[variable]
  X <- cbind(`(Intercept)` = 1, as.matrix(raw[, candidates, drop = FALSE]))
  q <- qr(X, tol = 1e-9)
  independent <- colnames(X)[q$pivot[seq_len(q$rank)]]
  r$columns <- setdiff(independent, "(Intercept)")
  r$column_map <- do.call(rbind, map)
  r$column_map$retained <- r$column_map$column %in% r$columns
  r$column_map$decision <- ifelse(
    r$column_map$retained,
    "retained",
    ifelse(
      r$column_map$column %in% candidates, "training linear dependence", "training zero variance"
    )
  )
  class(r) <- "phase4_recipe"
  r
}

p4_bake <- function(recipe, x) {
  if (!inherits(recipe, "phase4_recipe")) stop("Saved Phase 4 recipe required")
  p4_raw_encode(recipe, x)[, recipe$columns, drop = FALSE]
}
