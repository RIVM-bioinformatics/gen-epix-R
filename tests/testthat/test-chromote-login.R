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
