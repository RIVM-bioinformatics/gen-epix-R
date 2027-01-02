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

normalize_login_url <- function(url) {
    url <- trimws(url)
    if (!nzchar(url)) {
        stop("The login URL is empty.", call. = FALSE)
    }
    if (grepl("://", url, fixed = TRUE)) url else paste0("https://", url)
}

# Chrome or Chromium, as chromote finds it, or else Microsoft Edge.
find_login_browser <- function() {
    path <- suppressMessages(chromote::find_chrome())
    if (!is.null(path) && nzchar(path)) {
        return(path)
    }
    edge <- file.path(
        Sys.getenv(c("ProgramFiles(x86)", "ProgramFiles")),
        "Microsoft", "Edge", "Application", "msedge.exe"
    )
    edge <- edge[file.exists(edge)]
    if (length(edge) == 0L) {
        stop(
            "Browser login needs Chrome, Chromium or Edge. ",
            "Set CHROMOTE_CHROME to its executable.",
            call. = FALSE
        )
    }
    edge[[1L]]
}

# The port of the browser, which it writes to its profile folder when ready.
wait_for_debugging_port <- function(profile, timeout_seconds = 30) {
    port_file <- file.path(profile, "DevToolsActivePort")
    deadline <- Sys.time() + timeout_seconds
    while (Sys.time() < deadline) {
        if (file.exists(port_file)) {
            line <- readLines(port_file, n = 1L, warn = FALSE)
            port <- suppressWarnings(as.integer(line))
            if (length(port) == 1L && !is.na(port)) {
                return(port)
            }
        }
        Sys.sleep(0.1)
    }
    stop("The browser did not start.", call. = FALSE)
}

# chromote only starts browsers without a window, so start one with a window and
# attach to it. The profile folder keeps the login and is deleted afterwards.
start_login_browser <- function(profile) {
    process <- processx::process$new(find_login_browser(), c(
        "--remote-debugging-port=0", paste0("--user-data-dir=", profile),
        "--no-first-run", "--no-default-browser-check", "about:blank"
    ))
    port <- wait_for_debugging_port(profile)
    connection <- chromote::Chromote$new(
        browser = chromote::ChromeRemote$new("127.0.0.1", port)
    )
    list(process = process, connection = connection)
}

# A session of the blank page that the browser opened with.
attach_login_page <- function(connection) {
    targets <- connection$Target$getTargets()$targetInfos
    pages <- Filter(function(target) target$type == "page", targets)
    blank <- Filter(function(target) target$url == "about:blank", pages)
    page <- c(blank, pages)[[1L]]
    chromote::ChromoteSession$new(parent = connection, targetId = page$targetId)
}

close_login_browser <- function(browser, profile) {
    # Closing the connection first avoids error messages of the websocket.
    try(browser$connection$close(), silent = TRUE)
    browser$process$kill_tree()
    browser$process$wait(5000)
    unlink(profile, recursive = TRUE, force = TRUE)
}

open_login_page <- function(chromote_session, login_url) {
    navigation <- tryCatch(
        chromote_session$Page$navigate(login_url),
        error = function(error) list(errorText = conditionMessage(error))
    )
    if (!is.null(navigation$errorText)) {
        stop("Cannot open ", login_url, ": ", navigation$errorText, call. = FALSE)
    }
}

wait_for_access_token <- function(
    chromote_session,
    browser_process,
    timeout_seconds,
    poll_interval_seconds
) {
    deadline <- Sys.time() + timeout_seconds
    while (Sys.time() < deadline) {
        access_token <- tryCatch(
            read_chromote_access_token_during_login(chromote_session),
            error = function(error) {
                # The browser needs a moment to exit after its window is closed.
                browser_process$wait(2000)
                if (!browser_process$is_alive()) {
                    stop("The browser was closed before the login was complete.", call. = FALSE)
                }
                stop(error)
            }
        )
        if (!is.null(access_token)) {
            return(access_token)
        }
        Sys.sleep(poll_interval_seconds)
    }
    stop("Timed out waiting for the browser login to complete.", call. = FALSE)
}

#' Log in to a Gen-EpiX application through an interactive browser session.
#'
#' Opens a browser window at `login_url` and polls the browser's OIDC session
#' storage until an access token is available. Use browser_token_provider().
#'
#' @param login_url URL of the Gen-EpiX web application; `https://` is added
#'   when it has no scheme.
#' @param timeout_seconds Maximum time to wait for login completion.
#' @param poll_interval_seconds Time between browser-session polls.
#' @return A single access-token string.
#' @noRd
login_with_chromote <- function(
    login_url,
    timeout_seconds = 300,
    poll_interval_seconds = 1
) {
    if (!requireNamespace("chromote", quietly = TRUE) ||
        !requireNamespace("processx", quietly = TRUE)) {
        stop("Packages 'chromote' and 'processx' are required for browser login.", call. = FALSE)
    }
    login_url <- normalize_login_url(login_url)

    profile <- tempfile("genepixR-login-")
    browser <- start_login_browser(profile)
    on.exit(close_login_browser(browser, profile), add = TRUE)
    chromote_session <- attach_login_page(browser$connection)
    open_login_page(chromote_session, login_url)
    message("Complete the login in the browser window.")

    wait_for_access_token(
        chromote_session, browser$process, timeout_seconds, poll_interval_seconds
    )
}
