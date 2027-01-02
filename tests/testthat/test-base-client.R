test_that("the transport builds URLs, bodies and headers", {
    log <- local_requests(function(req, i) json_response(list(id = "1")))
    client <- transport_client(auth = TokenProviderAuth$new(function() "token-1"))

    result <- client$send_request(
        "ThingCommand", "POST", "/things",
        body = list(case_ids = list("a"), name = "x"),
        query = list(limit = 100000, offset = NULL)
    )

    req <- log$requests[[1L]]
    expect_equal(result, list(id = "1"))
    expect_equal(req$url, "https://api.example:8000/v1/things?limit=100000")
    expect_equal(req$method, "POST")
    expect_equal(request_header(req, "Authorization"), "Bearer token-1")
    body <- jsonlite::toJSON(httr2::req_get_body(req), auto_unbox = TRUE)
    expect_equal(as.character(body), '{"case_ids":["a"],"name":"x"}')
})

test_that("an empty response body gives NULL", {
    local_requests(function(req, i) httr2::response(status_code = 200L))
    expect_null(transport_client()$send_request("ThingCommand", "DELETE", "/things/1"))
})

test_that("a remote error keeps the status and the server detail", {
    local_requests(function(req, i) json_response(list(detail = "Not allowed"), 403L))
    error <- expect_error(
        transport_client()$send_request("ThingCommand", "GET", "/things"),
        class = "genepix_remote_error"
    )
    expect_equal(error$status_code, 403L)
    expect_match(conditionMessage(error), "ThingCommand. Not allowed", fixed = TRUE)
})

test_that("a retry policy retries temporary errors only", {
    policy <- RetryPolicy$new(retryable_status_codes = 503L, wait_schedule = c(0, 0))
    log <- local_requests(function(req, i) {
        if (i < 3L) json_response(status = 503L) else json_response(list(ok = TRUE))
    })
    client <- transport_client(retry_policy = policy)
    expect_message(
        expect_message(
            expect_equal(client$send_request("ThingCommand", "GET", "/a"), list(ok = TRUE)),
            "Retrying"
        ),
        "Retrying"
    )
    expect_length(log$requests, 3L)

    log <- local_requests(function(req, i) json_response(status = 500L))
    expect_error(client$send_request("ThingCommand", "GET", "/a"), class = "genepix_remote_error")
    expect_length(log$requests, 1L)
})

test_that("network errors are retried", {
    policy <- RetryPolicy$new(retryable_status_codes = integer(), wait_schedule = 0)
    log <- local_requests(function(req, i) {
        if (i == 1L) {
            stop(structure(
                class = c("httr2_failure", "error", "condition"),
                list(message = "connection refused", call = NULL)
            ))
        }
        json_response(list(ok = TRUE))
    })
    expect_message(
        transport_client(retry_policy = policy)$send_request("ThingCommand", "GET", "/a"),
        "Retrying"
    )
    expect_length(log$requests, 2L)
})

test_that("a token provider renews the token once on a 401", {
    tokens <- c("old", "new", "unused")
    calls <- 0L
    auth <- TokenProviderAuth$new(function() {
        calls <<- calls + 1L
        tokens[[calls]]
    })
    log <- local_requests(function(req, i) {
        if (request_header(req, "Authorization") == "Bearer old") {
            json_response(status = 401L)
        } else {
            json_response(list(ok = TRUE))
        }
    })
    client <- transport_client(auth = auth)
    expect_equal(client$send_request("ThingCommand", "GET", "/a"), list(ok = TRUE))
    expect_length(log$requests, 2L)

    local_requests(function(req, i) json_response(status = 401L))
    error <- expect_error(
        transport_client(auth = auth)$send_request("ThingCommand", "GET", "/a"),
        class = "genepix_remote_error"
    )
    expect_equal(error$status_code, 401L)
})

test_that("a form stream sends no authorization header", {
    log <- local_requests(function(req, i) {
        httr2::response(body = charToRaw(">case\nACGT\n"))
    })
    client <- transport_client(auth = TokenProviderAuth$new(function() "t"))
    text <- client$stream_request(
        "FastaCommand", "POST", "/fasta", form = list(token = "t", case_ids = c("a", "b"))
    )
    expect_equal(text, ">case\nACGT\n")
    expect_null(request_header(log$requests[[1L]], "Authorization"))

    chunks <- character()
    # A mocked response needs a streaming body for req_perform_connection().
    local_requests(function(req, i) {
        body <- httr2:::StreamingBody$new(rawConnection(charToRaw(">case\nACGT\n")))
        httr2::response(body = body)
    })
    client$stream_request(
        "FastaCommand", "POST", "/fasta", body = list(a = 1),
        on_chunk = function(chunk) chunks <<- c(chunks, chunk)
    )
    expect_equal(paste(chunks, collapse = ""), ">case\nACGT\n")
})

test_that("timeouts can be set per command", {
    client <- transport_client(default_request_timeout = 7)
    expect_equal(client$get_timeout("UploadCommand"), 7)
    client$set_timeout("UploadCommand", 45)
    expect_equal(client$get_timeout("UploadCommand"), 45)
    expect_error(client$set_timeout("UploadCommand", 0), "positive")
    expect_equal(client$host_url, "https://api.example:8000")
    expect_error(client$host <- "other", "read-only")
})
