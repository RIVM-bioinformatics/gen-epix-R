test_that("create_client uses the settings, the token and the retry policy", {
    log <- local_requests(function(req, i) json_response(list()))
    settings <- ClientSettings$new(host = "api.example", port = 8443)
    policy <- RetryPolicy$new(retryable_status_codes = 503L, wait_schedule = 0)

    client <- create_client("commondb", token = "t-1", retry_policy = policy, settings = settings)
    client$retrieve_outages(commondb_command$RetrieveOutagesCommand$new())

    expect_s3_class(client, "CommondbClient")
    expect_identical(client$retry_policy, policy)
    expect_equal(log$requests[[1L]]$url, "https://api.example:8443/v1/retrieve/outages")
    expect_equal(request_header(log$requests[[1L]], "Authorization"), "Bearer t-1")
    expect_equal(client$get_access_token(), "t-1")
    expect_error(
        create_client("commondb", token = "t", token_provider = function() "t", settings = settings),
        "not both"
    )
})
