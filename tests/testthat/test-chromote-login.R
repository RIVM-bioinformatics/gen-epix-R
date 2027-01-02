test_that("a login URL gets https when it has no scheme", {
    expect_equal(normalize_login_url(" casedb.example "), "https://casedb.example")
    expect_equal(normalize_login_url("http://localhost:3000/x"), "http://localhost:3000/x")
    expect_error(normalize_login_url(" "), "empty")
})

test_that("a page that cannot be opened stops the login", {
    session <- function(navigate) {
        page <- new.env()
        page$navigate <- function(url) navigate()
        list(Page = page)
    }
    expect_null(open_login_page(session(function() list(frameId = "f")), "https://x"))
    expect_error(
        open_login_page(session(function() list(errorText = "net::ERR_NAME_NOT_RESOLVED")), "https://x"),
        "Cannot open https://x: net::ERR_NAME_NOT_RESOLVED"
    )
    expect_error(
        open_login_page(session(function() stop("Cannot navigate to invalid URL")), "x"),
        "Cannot open x: Cannot navigate to invalid URL"
    )
})

test_that("the debugging port comes from the profile of the browser", {
    profile <- withr::local_tempdir()
    expect_error(wait_for_debugging_port(profile, timeout_seconds = 0.2), "did not start")
    writeLines(c("53210", "/devtools/browser/x"), file.path(profile, "DevToolsActivePort"))
    expect_equal(wait_for_debugging_port(profile), 53210L)
})

test_that("the token is polled until it is there or the window is closed", {
    session <- function(values) {
        runtime <- new.env()
        runtime$evaluate <- function(...) {
            value <- values[[1L]]
            values <<- values[-1L]
            if (inherits(value, "error")) stop(value)
            list(result = list(value = value))
        }
        list(Runtime = runtime)
    }
    alive <- function(state) list(wait = function(timeout) NULL, is_alive = function() state)
    lost <- simpleError("Session has been closed.")

    expect_equal(
        wait_for_access_token(session(list("", "t-1")), alive(TRUE), 5, 0),
        "t-1"
    )
    expect_error(
        wait_for_access_token(session(list(lost)), alive(FALSE), 5, 0),
        "closed before the login was complete"
    )
    expect_error(
        wait_for_access_token(session(list(lost)), alive(TRUE), 5, 0),
        "Session has been closed"
    )
    expect_error(wait_for_access_token(session(list()), alive(TRUE), 0, 0), "Timed out")
})

test_that("the browser login reads the token of the session", {
    expect_equal(
        chromote_access_token_value(list(result = list(value = "browser-token"))),
        "browser-token"
    )
    expect_null(chromote_access_token_value(list(result = list(subtype = "null"))))
})

test_that("the browser login ignores navigation errors only", {
    session <- function(message) {
        runtime <- new.env()
        runtime$evaluate <- function(...) stop(message)
        list(Runtime = runtime)
    }
    expect_null(read_chromote_access_token_during_login(session(
        "Chromote: timed out waiting for response to command Runtime.evaluate"
    )))
    expect_error(
        read_chromote_access_token_during_login(session("Chromote: websocket disconnected")),
        "websocket disconnected"
    )
})
