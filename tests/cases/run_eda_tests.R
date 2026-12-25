run_eda_tests <- function(root, full, undergraduate, a, bundle) {
  source(file.path(root, "tests/cases/eda_cases.R"), local = TRUE)
  cases <- eda_test_cases(root, full, undergraduate, a, bundle)
  out <- file.path(root, "outputs/eda")
  if (requireNamespace("testthat", quietly = TRUE)) {
    env <- new.env(parent = environment())
    env$.cases <- cases
    result <- testthat::test_file(
      file.path(root, "tests/cases/run_cases.R"),
      env = env,
      reporter = "summary",
      stop_on_failure = FALSE
    )
    native <- as.data.frame(result)
    saveRDS(result, file.path(out, "testthat_results.rds"))
    writeLines(capture.output(print(native)), file.path(out, "testthat_results.txt"))
    summary <- data.frame(
      test = native$test,
      status = ifelse(
        native$failed > 0 | native$error, "FAIL", ifelse(native$skipped, "SKIP", "PASS")
      ),
      engine = "testthat"
    )
  } else {
    summary <- do.call(rbind, lapply(names(cases), function(n) {
      e <- tryCatch({
        cases[[n]]()
        NULL
      }, error = identity)
      data.frame(test = n, status = if (is.null(e)) "PASS" else "FAIL", engine = "base-R")
    }))
  }
  write_table(summary, file.path(out, "tests.csv"))
  print(table(summary$status))
  summary
}
