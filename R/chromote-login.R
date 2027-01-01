#' JavaScript used to read the OIDC access token from a browser session.
#'
#' @keywords internal
#' @noRd
CHROMOTE_ACCESS_TOKEN_SCRIPT <- paste0(
    "(() => {",
    "const key = Object.keys(sessionStorage)",
    ".find((key) => key.startsWith('oidc.user:'));",
    "if (!key) return null;",
    "const user = JSON.parse(sessionStorage.getItem(key));",
    "return user.access_token || null;",
    "})()"
)

chromote_access_token_value <- function(evaluation_result) {
    access_token <- tryCatch(
        evaluation_result$result$value,
        error = function(error) NULL
    )
    if (!is.character(access_token) || length(access_token) != 1L) {
        return(NULL)
    }
    if (!nzchar(access_token)) {
        return(NULL)
    }
    access_token
}

read_chromote_access_token <- function(
    chromote_session,
    timeout_seconds = 2
) {
    evaluation_result <- chromote_session$Runtime$evaluate(
        CHROMOTE_ACCESS_TOKEN_SCRIPT,
        returnByValue = TRUE,
        timeout_ = timeout_seconds
    )
    chromote_access_token_value(evaluation_result)
}

is_chromote_navigation_error <- function(error) {
    message <- conditionMessage(error)
    transient_messages <- c(
        "timed out waiting for response to command Runtime.evaluate",
        "Cannot find context with specified id",
        "Execution context was destroyed"
    )
    any(vapply(transient_messages, grepl, logical(1), x = message, fixed = TRUE))
}

handle_chromote_login_read_error <- function(error) {
    if (is_chromote_navigation_error(error)) {
        return(NULL)
    }
    stop(error)
}

read_chromote_access_token_during_login <- function(chromote_session) {
    tryCatch(
        read_chromote_access_token(chromote_session),
        error = handle_chromote_login_read_error
    )
}

#' Log in to a Gen-EpiX application through an interactive browser session.
#'
#' Opens a Chromote viewer at `login_url` and polls the browser's OIDC session
#' storage until an access token is available. Use browser_token_provider().
#'
#' @param login_url URL of the Gen-EpiX web application login page.
#' @param timeout_seconds Maximum time to wait for login completion.
#' @param poll_interval_seconds Time between browser-session polls.
#' @return A single access-token string.
#' @noRd
login_with_chromote <- function(
    login_url,
    timeout_seconds = 300,
    poll_interval_seconds = 1
) {
    if (!requireNamespace("chromote", quietly = TRUE)) {
        stop("Package 'chromote' is required for browser login.", call. = FALSE)
    }

    chromote_session <- chromote::ChromoteSession$new()
    on.exit(chromote_session$close(), add = TRUE)
    chromote_session$go_to(login_url)
    chromote_session$view()
    message("Complete the login in the Chromote viewer.")

    deadline <- Sys.time() + timeout_seconds
    while (Sys.time() < deadline) {
        access_token <- read_chromote_access_token_during_login(chromote_session)
        if (!is.null(access_token)) {
            return(access_token)
        }
        Sys.sleep(poll_interval_seconds)
    }

    stop("Timed out waiting for the browser login to complete.", call. = FALSE)
}
