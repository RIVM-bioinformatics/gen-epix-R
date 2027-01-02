# Runs the template with typed answers. The client that it creates is replaced by
# one with two case types, and the line list is not retrieved.
run_template <- function(answers, secrets = character(), env = character()) {
    script <- system.file("templates", "retrieve_line_list.R", package = "genepixR")
    skip_if(!nzchar(script), "genepixR is not installed")
    log <- new.env()
    log$prompts <- character()
    environment <- new.env()
    environment$interactive <- function() TRUE
    environment$readline <- function(prompt) {
        log$prompts <- c(log$prompts, prompt)
        answer <- answers[[1L]]
        answers <<- answers[-1L]
        answer
    }
    withr::local_options(askpass = function(prompt) {
        secret <- secrets[[1L]]
        secrets <<- secrets[-1L]
        secret
    })
    withr::local_envvar(CASEDB_API_URL = NA, CASEDB_SSL_CERT_FILE = NA)
    withr::local_envvar(env)
    environment$create_client <- function(app, ...) {
        log$client <- list(app = app, ...)
        list(crud = function(cmd) {
            list(list(id = ID, name = "Zoster"), list(id = ID2, name = "Anthrax"))
        })
    }
    environment$retrieve_line_list <- function(casedb_client, case_type_id) {
        log$case_type_id <- case_type_id
        data.frame(case_id = sprintf("case-%d", 1:7))
    }
    log$output <- capture.output(sys.source(script, envir = environment))
    log$line_list <- environment$line_list
    log
}

test_that("a pasted token connects and the chosen case type is retrieved", {
    log <- run_template(
        answers = list("api.casedb.example/v1/", "1", "3", "2"),
        secrets = "Bearer t-1"
    )

    expect_equal(log$client$app, "casedb")
    expect_equal(log$client$token, "t-1")
    settings <- log$client$settings
    expect_equal(
        list(settings$protocol, settings$host, settings$port, settings$default_request_timeout),
        list("HTTPS", "api.casedb.example", 443L, 60)
    )
    # Case types are listed by name.
    expect_true(any(grepl("1. Anthrax", log$output, fixed = TRUE)))
    expect_true(any(grepl("Enter a number from 1 to 2.", log$output, fixed = TRUE)))
    expect_equal(log$case_type_id, ID)
    expect_true(any(grepl("case-5", log$output, fixed = TRUE)))
    expect_false(any(grepl("case-6", log$output, fixed = TRUE)))
    expect_equal(nrow(log$line_list), 7L)
})

test_that("a token file or a browser login gives a token provider", {
    file <- withr::local_tempfile()
    writeLines("t-file", file)
    log <- run_template(
        answers = list("", "2", file, "1"),
        env = c(CASEDB_API_URL = "http://localhost:8000")
    )

    expect_equal(log$client$token_provider(), "t-file")
    expect_equal(
        list(log$client$settings$protocol, log$client$settings$port), list("HTTP", 8000L)
    )

    log <- run_template(answers = list("api.casedb.example", "3", "https://casedb.example", "1"))
    expect_true(is.function(log$client$token_provider))
    expect_error(run_template(answers = list("x.example", "3", "")), "No web application URL")
})

test_that("a client ID and secret give client-credentials settings", {
    log <- run_template(
        answers = list("https://api.casedb.example", "4", "https://idp.example", "id", "", "1"),
        secrets = "s-1"
    )

    settings <- log$client$settings
    expect_equal(settings$oauth_discovery_url, "https://idp.example")
    expect_equal(settings$oauth_client_id, "id")
    expect_equal(settings$oauth_client_secret(), "s-1")
    expect_equal(settings$oauth_scope, "openid profile email")
    expect_null(log$client$token)
})

test_that("an unusable URL or an empty secret stops the script", {
    expect_error(run_template(answers = list("")), "Enter the base URL")
    expect_error(run_template(answers = list("ftp://x.example")), "https:// or http://")
    expect_error(run_template(answers = list("x.example/api")), "without a path")
    expect_error(run_template(answers = list("x.example", "1"), secrets = " "), "No access token")
})
