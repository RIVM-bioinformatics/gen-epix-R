test_that("client credentials get, cache and renew a token", {
    log <- local_requests(function(req, i) {
        if (grepl("openid-configuration$", req$url)) {
            return(json_response(list(token_endpoint = "https://idp.example/token")))
        }
        json_response(list(access_token = paste0("token-", i), expires_in = 3600))
    })
    auth <- ClientCredentialsAuth$new(
        client_id = "client",
        client_secret = function() "secret",
        scope = "api",
        discovery_url = "https://idp.example/.well-known/openid-configuration"
    )

    expect_equal(auth$access_token(), "token-2")
    expect_equal(auth$access_token(), "token-2")
    expect_length(log$requests, 2L)
    token_request <- log$requests[[2L]]
    expect_equal(request_header(token_request, "Authorization"), "Basic Y2xpZW50OnNlY3JldA==")
    form <- httr2::req_get_body(token_request)
    expect_equal(as.character(form$grant_type), "client_credentials")
    expect_equal(as.character(form$scope), "api")

    auth$invalidate()
    expect_equal(auth$access_token(), "token-3")
})

test_that("a token without a lifetime is not cached", {
    log <- local_requests(function(req, i) json_response(list(access_token = "t")))
    auth <- ClientCredentialsAuth$new(
        client_id = "c", client_secret = function() "s",
        token_endpoint = "https://idp.example/token"
    )
    auth$access_token()
    auth$access_token()
    expect_length(log$requests, 2L)
})

test_that("failed token requests are retried and reported as auth errors", {
    log <- local_requests(function(req, i) json_response(status = 500L))
    auth <- ClientCredentialsAuth$new(
        client_id = "c", client_secret = function() "s",
        token_endpoint = "https://idp.example/token", retry_delay = 0
    )
    error <- expect_error(auth$access_token(), class = "genepix_auth_error")
    expect_length(log$requests, 3L)
    policy <- RetryPolicy$new(retryable_status_codes = 500L, wait_schedule = 0)
    expect_true(policy$is_auth_failure(error))
})

test_that("a provider token is cached until its exp claim", {
    calls <- 0L
    expiry <- as.numeric(Sys.time()) + 3600
    auth <- TokenProviderAuth$new(function() {
        calls <<- calls + 1L
        jwt(list(exp = expiry))
    })
    auth$access_token()
    auth$access_token()
    expect_equal(calls, 1L)

    expiry <- as.numeric(Sys.time()) + 10
    auth$invalidate()
    auth$access_token()
    auth$access_token()
    expect_equal(calls, 3L)
})

test_that("printing shows no secrets", {
    auth <- ClientCredentialsAuth$new(
        client_id = "c", client_secret = function() "very-secret",
        token_endpoint = "https://idp.example/token"
    )
    output <- capture.output(print(auth), print(TokenProviderAuth$new(function() "very-secret")))
    expect_false(any(grepl("very-secret", output, fixed = TRUE)))
})

test_that("token files are read and resolved", {
    directory <- withr::local_tempdir()
    withr::local_dir(directory)
    expect_null(resolve_token(NULL, NULL, "casedb"))
    writeLines("  file-token  ", ".token.casedb")
    expect_equal(resolve_token(NULL, NULL, "CASEDB"), "file-token")
    expect_equal(resolve_token("explicit", NULL, "casedb"), "explicit")
    expect_equal(token_file_provider(".token.casedb")(), "file-token")
    writeLines("", "empty")
    expect_error(read_token_file("empty"), "empty")
    expect_error(default_token_file("other"), "Unsupported app")
})
