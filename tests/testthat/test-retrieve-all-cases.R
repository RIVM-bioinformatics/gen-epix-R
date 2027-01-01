test_that("retrieve_all_cases.R stops on a truncated query result", {
    script <- system.file("scripts", "retrieve_all_cases.R", package = "genepixR")
    skip_if(!nzchar(script), "genepixR is not installed")
    output <- withr::local_tempfile(fileext = ".rds")
    withr::local_envvar(CASEDB_PORT = "8000", GEN_EPIX_ACCESS_TOKEN = "test-token")
    local_requests(function(req, i) {
        json_response(list(
            case_query = list(case_type_id = "00000000-0000-0000-0000-000000000001"),
            case_ids = list("00000000-0000-0000-0000-000000000002"),
            is_max_results_exceeded = TRUE
        ))
    })
    environment <- new.env()
    environment$commandArgs <- function(...) {
        c("00000000-0000-0000-0000-000000000001", output)
    }

    expect_error(sys.source(script, envir = environment), "would be incomplete")
    expect_false(file.exists(output))
})
