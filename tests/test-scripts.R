# The retrieve_all_cases.R script must not write a truncated result.
if (!requireNamespace("genepixR", quietly = TRUE)) {
    message("Skipping script test; install genepixR to run it.")
} else {
    script <- system.file("scripts", "retrieve_all_cases.R", package = "genepixR")
    output <- tempfile(fileext = ".rds")
    Sys.setenv(GEN_EPIX_ACCESS_TOKEN = "test-token")

    httr2::local_mocked_responses(function(req) {
        httr2::response_json(body = list(
            case_ids = list("case-1"),
            is_max_results_exceeded = TRUE
        ))
    })
    environment <- new.env()
    environment$commandArgs <- function(...) {
        c("https://casedb.example", "case-type-id", output)
    }
    message <- tryCatch(
        {
            sys.source(script, envir = environment)
            ""
        },
        error = conditionMessage
    )
    Sys.unsetenv("GEN_EPIX_ACCESS_TOKEN")
    stopifnot(
        grepl("would be incomplete", message, fixed = TRUE),
        !file.exists(output)
    )
    cat("retrieve_all_cases.R stops on a truncated query result.\n")
}
