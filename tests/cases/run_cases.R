# Runs the named checks that the caller supplies in `.cases`.
for (case_name in names(.cases)) {
  local({
    label <- case_name
    case <- .cases[[label]]
    testthat::test_that(label, {
      case()
      testthat::succeed()
    })
  })
}
