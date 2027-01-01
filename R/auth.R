# Token sources of the clients. Each class has an access_token(configure) method,
# an invalidate() method and a retries_unauthorized field.

#' Authentication with the OAuth2 client-credentials flow
#'
#' @description
#' Gets an access token with a client ID and a client secret and renews it
#' shortly before it expires. The secret is read each time a token is requested,
#' so the object does not contain it.
#' @export
ClientCredentialsAuth <- R6::R6Class(
    "ClientCredentialsAuth",
    public = list(
        #' @field retries_unauthorized Whether a 401 response renews the token
        #'   and repeats the request once.
        retries_unauthorized = FALSE,

        #' @description Create client-credentials authentication.
        #' @param client_id OAuth client identifier.
        #' @param client_secret Function that returns the client secret, for
        #'   example from [secret_from_env()].
        #' @param scope Optional space-separated scopes to request.
        #' @param discovery_url OpenID Connect discovery document.
        #' @param token_endpoint Token endpoint, used instead of discovery.
        #' @param refresh_margin Seconds before expiry to renew the token.
        #' @param timeout Timeout of discovery and token requests in seconds.
        #' @param max_retries Retries of a failed token request.
        #' @param retry_delay Seconds between token request attempts.
        initialize = function(
            client_id,
            client_secret,
            scope = NULL,
            discovery_url = NULL,
            token_endpoint = NULL,
            refresh_margin = 60,
            timeout = 10,
            max_retries = 2,
            retry_delay = 1
        ) {
            if (!is_single_string(client_id)) {
                stop("A non-empty OAuth client ID is required.", call. = FALSE)
            }
            if (!is.function(client_secret)) {
                stop("client_secret must be a function that returns the secret.", call. = FALSE)
            }
            if (!is_single_string(discovery_url) && !is_single_string(token_endpoint)) {
                stop("A discovery URL or a token endpoint is required.", call. = FALSE)
            }
            private$client_id <- client_id
            private$client_secret <- client_secret
            private$scope <- scope
            private$discovery_url <- discovery_url
            private$token_endpoint <- token_endpoint
            private$refresh_margin <- refresh_margin
            private$timeout <- timeout
            private$max_retries <- max_retries
            private$retry_delay <- retry_delay
        },

        #' @description Return a valid access token.
        #' @param configure Function that applies the TLS settings to a request.
        access_token = function(configure = identity) {
            now <- as.numeric(Sys.time())
            if (!is.null(private$cache) &&
                private$cache$expires_at > now + private$refresh_margin) {
                return(private$cache$token)
            }
            response <- private$request_token(configure)
            token <- response$access_token
            if (!is_single_string(token)) {
                stop_auth_error("The token response does not contain an access token.")
            }
            expires_in <- response$expires_in
            private$cache <- if (is.numeric(expires_in) && length(expires_in) == 1L &&
                is.finite(expires_in)) {
                list(token = token, expires_at = now + expires_in)
            }
            token
        },

        #' @description Drop the cached token.
        invalidate = function() {
            private$cache <- NULL
            invisible(self)
        },

        #' @description Print the object without secrets.
        #' @param ... Ignored.
        print = function(...) {
            cat("<ClientCredentialsAuth client_id=", private$client_id, ">\n", sep = "")
            invisible(self)
        }
    ),
    private = list(
        client_id = NULL,
        client_secret = NULL,
        scope = NULL,
        discovery_url = NULL,
        token_endpoint = NULL,
        refresh_margin = NULL,
        timeout = NULL,
        max_retries = NULL,
        retry_delay = NULL,
        cache = NULL,

        perform_json = function(request, configure) {
            request <- httr2::req_timeout(request, private$timeout)
            response <- httr2::req_perform(configure(request))
            jsonlite::fromJSON(httr2::resp_body_string(response), simplifyVector = FALSE)
        },

        endpoint = function(configure) {
            if (is.null(private$token_endpoint)) {
                discovery <- private$perform_json(
                    httr2::request(private$discovery_url), configure
                )
                if (!is_single_string(discovery$token_endpoint)) {
                    stop_auth_error(
                        "The discovery document does not contain a token endpoint."
                    )
                }
                private$token_endpoint <- discovery$token_endpoint
            }
            private$token_endpoint
        },

        request_token = function(configure) {
            secret <- private$client_secret()
            if (!is_single_string(secret)) {
                stop_auth_error("The client secret is empty.")
            }
            form <- list(grant_type = "client_credentials")
            if (!is.null(private$scope)) {
                form$scope <- private$scope
            }
            for (attempt in seq_len(private$max_retries + 1L)) {
                result <- tryCatch(
                    {
                        request <- httr2::request(private$endpoint(configure))
                        request <- httr2::req_auth_basic(request, private$client_id, secret)
                        request <- do.call(httr2::req_body_form, c(list(request), form))
                        private$perform_json(request, configure)
                    },
                    error = identity
                )
                if (!inherits(result, "error")) {
                    return(result)
                }
                if (attempt <= private$max_retries) {
                    Sys.sleep(private$retry_delay)
                }
            }
            stop_auth_error(
                paste("Token retrieval failed:", conditionMessage(result)),
                parent = result
            )
        }
    )
)

# Expiry time of a JWT in seconds since the epoch, or NULL when unknown. The
# signature is not verified: the server verifies it on each request.
jwt_expiry <- function(token) {
    parts <- strsplit(token, ".", fixed = TRUE)[[1L]]
    if (length(parts) != 3L) {
        return(NULL)
    }
    claims <- tryCatch(
        jsonlite::fromJSON(rawToChar(jsonlite::base64url_dec(parts[[2L]]))),
        error = function(error) NULL
    )
    if (is.numeric(claims$exp)) claims$exp else NULL
}

#' Authentication with a token from a function
#'
#' @description
#' Calls a function that returns a bearer token, for example to use the token of
#' a person. The token is cached until shortly before its `exp` claim; a token
#' without that claim is cached until the server answers 401. On a 401 response
#' the function is called again and the request is repeated once.
#'
#' Use it also for a fixed token, a token file or a browser login:
#' `TokenProviderAuth$new(function() token)`,
#' `TokenProviderAuth$new(token_file_provider(".token.casedb"))` or
#' `TokenProviderAuth$new(browser_token_provider(login_url))`.
#' @export
TokenProviderAuth <- R6::R6Class(
    "TokenProviderAuth",
    public = list(
        #' @field retries_unauthorized Whether a 401 response renews the token
        #'   and repeats the request once.
        retries_unauthorized = TRUE,

        #' @description Create token provider authentication.
        #' @param token_provider Function that returns a bearer token.
        #' @param refresh_margin Seconds before expiry to renew the token.
        initialize = function(token_provider, refresh_margin = 60) {
            if (!is.function(token_provider)) {
                stop("token_provider must be a function.", call. = FALSE)
            }
            private$token_provider <- token_provider
            private$refresh_margin <- refresh_margin
        },

        #' @description Return a valid access token.
        #' @param configure Not used.
        access_token = function(configure = identity) {
            now <- as.numeric(Sys.time())
            if (!is.null(private$cache) &&
                private$cache$expires_at > now + private$refresh_margin) {
                return(private$cache$token)
            }
            token <- tryCatch(
                private$token_provider(),
                error = function(error) {
                    stop_auth_error(
                        paste("Token provider failed to supply a token:", conditionMessage(error)),
                        parent = error
                    )
                }
            )
            if (!is_single_string(token)) {
                stop_auth_error("Token provider returned no token.")
            }
            private$cache <- list(token = token, expires_at = or_else(jwt_expiry(token), Inf))
            token
        },

        #' @description Drop the cached token.
        invalidate = function() {
            private$cache <- NULL
            invisible(self)
        },

        #' @description Print the object without secrets.
        #' @param ... Ignored.
        print = function(...) {
            cat("<TokenProviderAuth>\n")
            invisible(self)
        }
    ),
    private = list(token_provider = NULL, refresh_margin = NULL, cache = NULL)
)

#' Read a secret from an environment variable or a `.env` file
#'
#' The secret is read each time the returned function is called, so objects that
#' keep the function do not contain the secret.
#'
#' @param name Name of the environment variable.
#' @param env_file Path of a `.env` file, used when the variable is not set.
#' @return A function that returns the secret.
#' @export
secret_from_env <- function(name, env_file = ".env") {
    force(name)
    force(env_file)
    function() {
        value <- read_setting(name, read_env_file(env_file))
        if (is.null(value)) {
            stop_auth_error(paste("Environment variable", name, "is not set."))
        }
        value
    }
}

#' Token providers
#'
#' Functions that create the `token_provider` of `create_client()` or
#' [TokenProviderAuth].
#'
#' @param path Path of a file that contains a bearer token.
#' @return A function that returns a bearer token.
#' @name token_providers
NULL

#' @rdname token_providers
#' @export
token_file_provider <- function(path) {
    force(path)
    function() read_token_file(path)
}

#' @rdname token_providers
#' @param login_url URL of the Gen-EpiX web application login page.
#' @param timeout_seconds Maximum time to wait for the login.
#' @export
browser_token_provider <- function(login_url, timeout_seconds = 300) {
    force(login_url)
    force(timeout_seconds)
    function() login_with_chromote(login_url, timeout_seconds = timeout_seconds)
}

#' Token files
#'
#' @description
#' `read_token_file()` reads a bearer token from a file. `default_token_file()`
#' gives the default token file `.token.<app>`. `resolve_token()` returns the
#' explicit token, else the token of the explicit file, else the token of the
#' default token file.
#'
#' @param token_file Path of a token file.
#' @param app Application name: `casedb`, `seqdb`, `omopdb` or `commondb`.
#' @param token Bearer token.
#' @return `read_token_file()` returns the token; `default_token_file()` a path;
#'   `resolve_token()` the token or `NULL`.
#' @name token_files
NULL

#' @rdname token_files
#' @export
read_token_file <- function(token_file) {
    if (!file.exists(token_file)) {
        stop("Token file not found: ", token_file, call. = FALSE)
    }
    token <- trimws(paste(readLines(token_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
    if (!nzchar(token)) {
        stop("Token file is empty: ", token_file, call. = FALSE)
    }
    token
}

#' @rdname token_files
#' @export
default_token_file <- function(app) {
    paste0(".token.", parse_app(app))
}

#' @rdname token_files
#' @export
resolve_token <- function(token, token_file, app) {
    if (is_single_string(token)) {
        return(token)
    }
    if (!is.null(token_file)) {
        return(read_token_file(token_file))
    }
    default_file <- default_token_file(app)
    if (file.exists(default_file)) read_token_file(default_file) else NULL
}
