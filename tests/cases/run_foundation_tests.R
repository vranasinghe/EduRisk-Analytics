run_phase1_tests <- function(
  root,
  data,
  undergraduate,
  force_base = identical(Sys.getenv("PHASE1_TEST_ENGINE"), "base")
) {
  source(file.path(root, "tests/cases/foundation_cases.R"), local = TRUE)
  cases <- phase1_test_cases(root, data, undergraduate)
  out <- file.path(root, "outputs", "data_quality")
  if (requireNamespace("testthat", quietly = TRUE) && !force_base) {
    env <- new.env(parent = environment())
    env$.cases <- cases
    results <- testthat::test_file(
      file.path(root, "tests/cases/run_cases.R"),
      env = env,
      reporter = "summary",
      stop_on_failure = FALSE
    )
    native <- as.data.frame(results)
    saveRDS(results, file.path(out, "testthat_results.rds"))
    summary <- data.frame(
      test = native$test,
      status = ifelse(
        native$failed > 0 | native$error, "FAIL", ifelse(native$skipped, "SKIP", "PASS")
      ),
      engine = "testthat",
      stringsAsFactors = FALSE
    )
    writeLines(capture.output(print(native)), file.path(out, "testthat_results.txt"))
  } else {
    summary <- do.call(rbind, lapply(names(cases), function(n) {
      e <- tryCatch({
        cases[[n]]()
        NULL
      }, error = identity)
      data.frame(
        test = n,
        status = if (is.null(e)) "PASS" else "FAIL",
        engine = "base-R",
        stringsAsFactors = FALSE
      )
    }))
  }
  write_table(summary, file.path(out, if (force_base) "tests_base_fallback.csv" else "tests.csv"))
  print(table(summary$status))
  summary
}
