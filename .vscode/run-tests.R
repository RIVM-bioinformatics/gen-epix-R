# Runs the test suites of the test.* launch configurations from the repository
# root, also after one of them failed:
#
#   Rscript .vscode/run-tests.R unit integration

run_unit_tests <- function() {
    # The generator tests of tools/ are Python unit tests.
    python <- Sys.which(c("python", "python3"))
    status <- system2(
        python[nzchar(python)][[1L]],
        c("-B", "-m", "unittest", "discover", "-s", "tools/tests")
    )
    testthat::test_local(stop_on_failure = TRUE)
    if (status != 0L) {
        stop("The Python tests failed.", call. = FALSE)
    }
}

run_integration_tests <- function() {
    testthat::test_dir("tests/integration", stop_on_failure = TRUE)
}

failed <- character()
for (suite in commandArgs(trailingOnly = TRUE)) {
    run <- switch(suite,
        unit = run_unit_tests,
        integration = run_integration_tests,
        stop("Unknown test suite: ", suite, call. = FALSE)
    )
    tryCatch(run(), error = function(error) {
        message(conditionMessage(error))
        failed <<- c(failed, suite)
    })
}
if (length(failed) > 0L) {
    stop("Failed test suites: ", paste(failed, collapse = ", "), call. = FALSE)
}
