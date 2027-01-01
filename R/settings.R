APPS <- c("casedb", "seqdb", "omopdb", "commondb")

parse_app <- function(app) {
    name <- if (is_single_string(app)) tolower(app) else ""
    if (!name %in% APPS) {
        stop(
            "Unsupported app. It must be one of ", paste(APPS, collapse = ", "), ".",
            call. = FALSE
        )
    }
    name
}

read_env_file <- function(path) {
    if (is.null(path) || !file.exists(path)) {
        return(list())
    }
    values <- list()
    for (line in trimws(readLines(path, warn = FALSE, encoding = "UTF-8"))) {
        line <- sub("^export\\s+", "", line)
        if (!nzchar(line) || startsWith(line, "#") || !grepl("=", line, fixed = TRUE)) {
            next
        }
        name <- trimws(sub("=.*$", "", line))
        value <- trimws(sub("^[^=]*=", "", line))
        if (grepl("^([\"']).*\\1$", value)) {
            value <- substring(value, 2L, nchar(value) - 1L)
        } else {
            value <- trimws(sub("\\s+#.*$", "", value))
        }
        values[[toupper(name)]] <- value
    }
    values
}

# Environment variables take precedence over the .env file.
read_setting <- function(name, file_values) {
    value <- Sys.getenv(name, unset = "")
    if (nzchar(value)) {
        return(value)
    }
    value <- file_values[[name]]
    if (is_single_string(value)) value else NULL
}

parse_flag <- function(value, name) {
    if (is.logical(value)) {
        return(value)
    }
    flag <- tolower(value)
    if (flag %in% c("1", "true", "t", "yes", "y", "on")) {
        return(TRUE)
    }
    if (flag %in% c("0", "false", "f", "no", "n", "off")) {
        return(FALSE)
    }
    stop(name, " must be a boolean.", call. = FALSE)
}

parse_number <- function(value, name) {
    number <- suppressWarnings(as.numeric(value))
    if (is.na(number)) {
        stop(name, " must be a number.", call. = FALSE)
    }
    number
}

#' Connection settings of a remote application
#'
#' @description
#' The counterpart of the Python `ClientSettings`. Use [load_client_settings()]
#' to read the settings from `<APP>_*` environment variables or a `.env` file.
#' @export
ClientSettings <- R6::R6Class(
    "ClientSettings",
    public = list(
        #' @field host Remote app host.
        host = "localhost",
        #' @field port Remote app port.
        port = NULL,
        #' @field protocol `HTTPS` or `HTTP`.
        protocol = "HTTPS",
        #' @field ssl_cert_file CA certificate file to trust.
        ssl_cert_file = NULL,
        #' @field disable_ssl_verification Whether TLS verification is off.
        disable_ssl_verification = FALSE,
        #' @field auth_protocol `OAUTH2` or `NONE`.
        auth_protocol = "OAUTH2",
        #' @field oauth_discover_from_remote Whether to use the discovery URL
        #'   instead of `oauth_token_endpoint`.
        oauth_discover_from_remote = TRUE,
        #' @field oauth_discovery_url OpenID Connect discovery document.
        oauth_discovery_url = NULL,
        #' @field oauth_token_endpoint Token endpoint.
        oauth_token_endpoint = NULL,
        #' @field oauth_client_id OAuth client identifier.
        oauth_client_id = NULL,
        #' @field oauth_client_secret Function that returns the client secret.
        oauth_client_secret = NULL,
        #' @field oauth_scope Scope of the client-credentials token.
        oauth_scope = NULL,
        #' @field default_request_timeout Request timeout in seconds.
        default_request_timeout = 5,

        #' @description Create settings; the fields are the arguments.
        #' @param ... Field values by name.
        initialize = function(...) {
            values <- list(...)
            fields <- names(ClientSettings$public_fields)
            unknown <- setdiff(names(values), fields)
            if (length(unknown) > 0L) {
                stop("Unknown settings: ", paste(unknown, collapse = ", "), call. = FALSE)
            }
            for (name in names(values)) {
                if (!is.null(values[[name]])) {
                    self[[name]] <- values[[name]]
                }
            }
            if (is.null(self$port)) {
                stop("The port setting is required.", call. = FALSE)
            }
            self$port <- as.integer(parse_number(self$port, "port"))
            self$protocol <- toupper(self$protocol)
            self$auth_protocol <- toupper(self$auth_protocol)
            self$disable_ssl_verification <- parse_flag(
                self$disable_ssl_verification, "disable_ssl_verification"
            )
            self$oauth_discover_from_remote <- parse_flag(
                self$oauth_discover_from_remote, "oauth_discover_from_remote"
            )
            self$default_request_timeout <- parse_number(
                self$default_request_timeout, "default_request_timeout"
            )
        },

        #' @description Print the settings without the secret.
        #' @param ... Ignored.
        print = function(...) {
            cat("<ClientSettings ", self$protocol, "://", self$host, ":", self$port, ">\n", sep = "")
            invisible(self)
        }
    )
)

#' Load the connection settings of an application
#'
#' Reads `<APP>_HOST`, `<APP>_PORT`, `<APP>_PROTOCOL`, the `<APP>_OAUTH_*`
#' variables and the other settings of [ClientSettings], where `<APP>` is the
#' upper-case application name. Environment variables take precedence over the
#' `.env` file.
#'
#' @param app Application name: `casedb`, `seqdb`, `omopdb` or `commondb`.
#' @param env_file Path of the `.env` file.
#' @return A [ClientSettings] object.
#' @export
load_client_settings <- function(app, env_file = ".env") {
    prefix <- paste0(toupper(parse_app(app)), "_")
    file_values <- read_env_file(env_file)
    fields <- setdiff(names(ClientSettings$public_fields), "oauth_client_secret")
    values <- list()
    for (field in fields) {
        values[[field]] <- read_setting(paste0(prefix, toupper(field)), file_values)
    }
    if (is.null(values$port)) {
        stop(
            "Missing required environment variable(s): ", prefix, "PORT. Check your .env file.",
            call. = FALSE
        )
    }
    secret_name <- paste0(prefix, "OAUTH_CLIENT_SECRET")
    if (!is.null(read_setting(secret_name, file_values))) {
        values$oauth_client_secret <- secret_from_env(secret_name, env_file)
    }
    do.call(ClientSettings$new, values)
}

# The token source for settings and an optional token provider.
auth_from_settings <- function(settings, token_provider = NULL, configure = identity) {
    if (!is.null(token_provider)) {
        return(TokenProviderAuth$new(token_provider))
    }
    if (settings$auth_protocol == "NONE") {
        return(NULL)
    }
    if (settings$auth_protocol != "OAUTH2") {
        stop("Auth protocol ", settings$auth_protocol, " is not supported.", call. = FALSE)
    }
    location <- if (settings$oauth_discover_from_remote) {
        "oauth_discovery_url"
    } else {
        "oauth_token_endpoint"
    }
    required <- c("oauth_client_id", "oauth_client_secret", "oauth_scope", location)
    missing <- required[vapply(required, function(name) is.null(settings[[name]]), logical(1))]
    if (length(missing) > 0L) {
        stop(
            "Missing OAuth settings: ", paste(missing, collapse = ", "), ".",
            call. = FALSE
        )
    }
    ClientCredentialsAuth$new(
        client_id = settings$oauth_client_id,
        client_secret = settings$oauth_client_secret,
        scope = settings$oauth_scope,
        discovery_url = if (settings$oauth_discover_from_remote) settings$oauth_discovery_url,
        token_endpoint = if (!settings$oauth_discover_from_remote) settings$oauth_token_endpoint
    )
}
