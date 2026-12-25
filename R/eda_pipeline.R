load_phase2_modules <- function(root, envir = parent.frame()) {
  for (f in c(
      "eda_descriptive.R", "eda_subgroups.R", "eda_missingness.R", "eda_outliers.R",
      "eda_correlations.R", "eda_visualizations.R", "eda_reporting.R"
    )) {
    sys.source(file.path(root, "R", f), envir = envir)
  }
}

eda_analysis <- function(full, undergraduate) {
  cohorts <- list(
    full = full,
    undergraduate = undergraduate,
    undergraduate_Pass = undergraduate[undergraduate$pass_status == "Pass", , drop = FALSE],
    undergraduate_Fail = undergraduate[undergraduate$pass_status == "Fail", , drop = FALSE]
  )
  numeric <- do.call(rbind, lapply(names(cohorts), function(n) eda_numeric_table(cohorts[[n]], n)))
  categories <- do.call(rbind, lapply(names(cohorts), function(n) {
    eda_category_table(cohorts[[n]], n)
  }))
  outliers <- do.call(rbind, lapply(c("full", "undergraduate"), function(n) {
    eda_outliers(cohorts[[n]], n)
  }))
  subgroup_vars <- unique(categories$variable)
  subgroups <- eda_subgroups(undergraduate, subgroup_vars)
  pearson <- eda_correlations(undergraduate)
  spearman <- eda_correlations(undergraduate, method = "spearman")
  predictor <- eda_correlations(undergraduate, eda_predictor_numeric(undergraduate))
  full_pearson <- eda_correlations(full)
  full_spearman <- eda_correlations(full, method = "spearman")
  ranking <- eda_score_ranking(pearson, spearman)
  display <- c(
    "exam_score",
    ranking$variable[!is.na(ranking$pearson) & abs(ranking$pearson) >= eda_config()$display_abs_r]
  )
  filtered <- list(
    correlation = pearson$correlation[display, display, drop = FALSE],
    n = pearson$n[display, display, drop = FALSE],
    method = "pearson"
  )
  missing <- eda_missingness(full, undergraduate)
  sampled <- eda_sample(undergraduate)
  academic <- c(
    "previous_exam_score", "study_hours_per_day", "practice_tests_completed",
    "attendance_percentage", "assignment_completion_rate", "exam_preparation_days",
    "time_management_score", "stress_level", "exam_anxiety_level", "sleep_hours"
  )
  bins <- do.call(rbind, lapply(academic, function(n) eda_bin_means(undergraduate, n)))
  outcomes <- do.call(rbind, lapply(c("full", "undergraduate"), function(n) {
    d <- cohorts[[n]]
    counts <- table(factor(d$pass_status, levels = c("Fail", "Pass")))
    data.frame(
      cohort = n,
      pass_status = names(counts),
      n = as.integer(counts),
      percentage = 100 * as.integer(counts) / nrow(d),
      denominator = nrow(d)
    )
  }))
  density <- do.call(rbind, lapply(c("full", "undergraduate"), function(n) {
    d <- stats::density(cohorts[[n]]$exam_score, from = 0, to = 100, bw = "nrd0")
    data.frame(cohort = n, score = d$x, density = d$y, bandwidth = d$bw, n = d$n)
  }))
  practice <- do.call(rbind, lapply(sort(unique(undergraduate$performance_level)), function(g) {
    d <- undergraduate[undergraduate$performance_level == g, ]
    data.frame(category = g, as.list(eda_numeric(d$practice_tests_completed)), row.names = NULL)
  }))
  list(
    numeric = numeric,
    categories = categories,
    outliers = outliers,
    subgroups = subgroups,
    pearson = pearson,
    spearman = spearman,
    full_pearson = full_pearson,
    full_spearman = full_spearman,
    predictor_pearson = predictor,
    ranking = ranking,
    filtered = filtered,
    missing = missing,
    bins = bins,
    bins_by_difficulty = eda_bin_means(undergraduate, "previous_exam_score", by = "exam_difficulty"),
    outcomes = outcomes,
    density = density,
    practice_by_performance = practice,
    sample_ids = data.frame(student_id = sampled$student_id, seed = eda_config()$seed),
    sample_data = sampled
  )
}

eda_write_tables <- function(a, root) {
  out <- file.path(root, "outputs/eda/tables")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  tables <- list(
    numerical_descriptives = a$numeric,
    categorical_frequencies = a$categories,
    outliers = a$outliers,
    subgroups = a$subgroups,
    missingness = a$missing$summary,
    missing_patterns = a$missing$patterns,
    complete_cases = a$missing$complete,
    missing_indicator_relationships = a$missing$relationships,
    ingestion_tokens = a$missing$ingestion,
    correlation_ranking = a$ranking,
    correlation_pairs = eda_cor_long(a$pearson),
    correlation_spearman_pairs = eda_cor_long(a$spearman),
    correlation_predictor_pairs = eda_cor_long(a$predictor_pearson),
    bin_means = a$bins,
    bin_means_by_difficulty = a$bins_by_difficulty,
    outcome_distribution = a$outcomes,
    score_density = a$density,
    practice_by_performance = a$practice_by_performance,
    scatter_sample_ids = a$sample_ids
  )
  for (n in names(tables)) write_table(tables[[n]], file.path(out, paste0(n, ".csv")))
  matrices <- list(
    correlation_pearson = a$pearson$correlation,
    correlation_spearman = a$spearman$correlation,
    correlation_pairwise_n = a$pearson$n,
    correlation_predictor_only = a$predictor_pearson$correlation,
    correlation_filtered_display = a$filtered$correlation,
    correlation_full_source_pearson = a$full_pearson$correlation,
    correlation_full_source_spearman = a$full_spearman$correlation,
    correlation_full_source_pairwise_n = a$full_pearson$n
  )
  for (n in names(matrices)) {
    utils::write.csv(matrices[[n]], file.path(out, paste0(n, ".csv")), na = "")
  }
  invisible(out)
}

run_phase2 <- function(root, full, undergraduate, mode = "smoke") {
  require_project_package("ggplot2")
  load_phase2_modules(root, envir = environment(run_phase2))
  saved <- readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))
  if (!identical(saved, undergraduate)) {
    stop("Phase 1 saved cohort differs from validated source filtering.", call. = FALSE)
  }
  ids_before <- saved$student_id
  missing_before <- colSums(is.na(saved))
  cat("Phase 2: computing non-imputed descriptive tables and correlations\n")
  a <- eda_analysis(full, saved)
  eda_write_tables(a, root)
  cat("Phase 2: exporting 20 ggplot2 figures as PNG and PDF\n")
  bundle <- eda_build_figures(saved, full, a, a$sample_data)
  warnings <- eda_export_figures(bundle, file.path(root, "outputs/eda/figures"))
  write_table(warnings, file.path(root, "outputs/eda/figure_warnings.csv"))
  write_table(bundle$metadata, file.path(root, "outputs/eda/tables/figure_metadata.csv"))
  eda_write_report(a, bundle, root)
  stopifnot(
    identical(ids_before, saved$student_id),
    identical(missing_before, colSums(is.na(saved)))
  )
  source(file.path(root, "tests/cases/run_eda_tests.R"), local = TRUE)
  tests <- run_eda_tests(root, full, saved, a, bundle)
  files <- c(
    list.files(file.path(root, "outputs/eda/tables"), full.names = TRUE),
    list.files(file.path(root, "outputs/eda/figures"), full.names = TRUE),
    file.path(root, "reports/eda_report.md")
  )
  write_table(
    data.frame(
      path = substring(files, nchar(root) + 2),
      bytes = file.info(files)$size,
      md5 = unname(tools::md5sum(files))
    ),
    file.path(root, "outputs/eda/artifact_manifest.csv")
  )
  write_table(
    environment_diagnostics(root, c("renv", "testthat", "ggplot2")),
    file.path(root, "outputs/eda/dependencies.csv")
  )
  writeLines(capture.output(sessionInfo()), file.path(root, "outputs/eda/session_info.txt"))
  write_table(
    data.frame(
      phase = 2,
      mode = mode,
      rows = nrow(full),
      undergraduates = nrow(saved),
      figures = nrow(bundle$metadata),
      tests = nrow(tests),
      passed = sum(tests$status == "PASS"),
      failed = sum(tests$status == "FAIL"),
      skipped = sum(tests$status == "SKIP"),
      imputation = "none",
      correlation_missingness = "pairwise complete",
      models = "none"
    ),
    file.path(root, "outputs/eda/run_manifest.csv")
  )
  invisible(verify_preservation(root))
  if (any(tests$status != "PASS")) {
    stop("Phase 2 validation did not fully pass; see outputs/eda/tests.csv.", call. = FALSE)
  }
  cat(
    sprintf(
      "Phase 2 complete: %d new tests passed; 20 figures in two formats. No formal inference or predictive fits.\n",
      nrow(tests)
    )
  )
  invisible(tests)
}
