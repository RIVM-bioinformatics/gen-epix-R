# Interactive line list of the cases of a CaseDB case type.
#
# Usage, in an R console or RStudio:
#   source("retrieve_line_list.R")
# or from a terminal:
#   Rscript retrieve_line_list.R
# Rscript shows a pasted token or client secret while you type it; an R console
# or RStudio hides it.
#
# Set CASEDB_API_URL to fill in the base URL in advance, and CASEDB_SSL_CERT_FILE
# to trust a private certificate. Afterwards, line_list holds all cases.

library(genepixR)

# Rscript reads the answers from one connection to the terminal.
terminal <- if (!interactive()) file("stdin", open = "r")

ask_text <- function(prompt, default = "") {
    prompt <- paste0(prompt, if (nzchar(default)) paste0(" [", default, "]"), ": ")
    answer <- if (interactive()) {
        readline(prompt)
    } else {
        cat(prompt)
        readLines(terminal, n = 1L)
    }
    if (length(answer) == 0L) {
        stop("No more input.", call. = FALSE)
    }
    answer <- trimws(answer)
    if (nzchar(answer)) answer else default
}

ask_secret <- function(prompt) {
    secret <- if (interactive()) {
        askpass::askpass(paste0(prompt, ": "))
    } else {
        ask_text(paste(prompt, "(visible)"))
    }
    if (is.null(secret) || !nzchar(trimws(secret))) {
        stop("No ", tolower(prompt), " given.", call. = FALSE)
    }
    trimws(secret)
}

choose_number <- function(title, options) {
    cat(title, paste0("  ", seq_along(options), ". ", options), sep = "\n")
    repeat {
        number <- suppressWarnings(as.integer(ask_text("Number")))
        if (!is.na(number) && number >= 1L && number <= length(options)) {
            return(number)
        }
        cat("Enter a number from 1 to ", length(options), ".\n", sep = "")
    }
}

parse_api_url <- function(url) {
    if (!nzchar(url)) {
        stop("Enter the base URL of the API, such as https://api.example.org.", call. = FALSE)
    }
    if (!grepl("://", url, fixed = TRUE)) {
        url <- paste0("https://", url)
    }
    parts <- httr2::url_parse(url)
    protocol <- toupper(parts$scheme)
    if (!protocol %in% c("HTTPS", "HTTP")) {
        stop("The URL must start with https:// or http://.", call. = FALSE)
    }
    # The client adds /v1 itself.
    if (!is.null(parts$path) && !grepl("^/*(v1/*)?$", parts$path)) {
        stop("Enter the base URL without a path.", call. = FALSE)
    }
    port <- if (is.null(parts$port)) c(HTTPS = 443L, HTTP = 80L)[[protocol]] else parts$port
    list(host = parts$hostname, port = as.integer(port), protocol = protocol)
}

connect <- function(api) {
    certificate <- Sys.getenv("CASEDB_SSL_CERT_FILE")
    settings <- function(...) {
        ClientSettings$new(
            host = api$host, port = api$port, protocol = api$protocol,
            ssl_cert_file = if (nzchar(certificate)) certificate,
            default_request_timeout = 60, ...
        )
    }
    method <- choose_number("How do you want to log in?", c(
        "Paste an access token",
        "Read a token from a file",
        "Log in with a browser",
        "Use a client ID and secret"
    ))
    if (method == 1L) {
        token <- sub("^Bearer\\s+", "", ask_secret("Access token"), ignore.case = TRUE)
        return(create_client("casedb", token = token, settings = settings()))
    }
    if (method == 2L) {
        provider <- token_file_provider(ask_text("Token file", default_token_file("casedb")))
        return(create_client("casedb", token_provider = provider, settings = settings()))
    }
    if (method == 3L) {
        url <- ask_text("URL of the CaseDB web application")
        if (!nzchar(url)) {
            stop("No web application URL given.", call. = FALSE)
        }
        provider <- browser_token_provider(url)
        return(create_client("casedb", token_provider = provider, settings = settings()))
    }
    discovery_url <- ask_text("OpenID Connect discovery URL")
    client_id <- ask_text("Client ID")
    secret <- ask_secret("Client secret")
    create_client("casedb", settings = settings(
        oauth_discovery_url = discovery_url,
        oauth_client_id = client_id,
        oauth_client_secret = function() secret,
        oauth_scope = ask_text("Scope", "openid profile email")
    ))
}

api <- parse_api_url(ask_text("Base URL of the CaseDB API", Sys.getenv("CASEDB_API_URL")))
client <- connect(api)

case_types <- client$crud(casedb_command$CaseTypeCrudCommand$new(operation = "READ_ALL"))
if (length(case_types) == 0L) {
    stop("You have no access to any case type.", call. = FALSE)
}
case_type_names <- vapply(case_types, function(case_type) case_type$name, "")
ordering <- order(case_type_names)
case_type <- case_types[[ordering[[choose_number("Case types:", case_type_names[ordering])]]]]

cat("Retrieving the cases of ", case_type$name, "...\n", sep = "")
line_list <- retrieve_line_list(client, case_type$id)
cat(nrow(line_list), "cases retrieved. The first five:\n")
print(utils::head(line_list, 5L))
