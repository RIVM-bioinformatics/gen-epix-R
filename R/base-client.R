format_query_value <- function(value) {
    if (is.numeric(value)) {
        return(format(value, scientific = FALSE, trim = TRUE, digits = 15))
    }
    if (is.logical(value)) {
        return(tolower(as.character(value)))
    }
    as.character(value)
}

join_route <- function(prefix, path) {
    paste0(sub("/+$", "", prefix), sub("^/*", "/", path))
}

command_class_name <- function(command_class) {
    if (inherits(command_class, "R6ClassGenerator")) {
        return(command_class$classname)
    }
    if (is_single_string(command_class)) {
        return(command_class)
    }
    stop("command_class must be a command class or its name.", call. = FALSE)
}

error_detail <- function(response) {
    # The body of a streaming response cannot be read here; it then has no detail.
    text <- tryCatch(
        if (httr2::resp_has_body(response)) httr2::resp_body_string(response),
        error = function(error) NULL
    )
    if (is.null(text)) {
        return(NULL)
    }
    parsed <- tryCatch(
        jsonlite::fromJSON(text, simplifyVector = FALSE),
        error = function(error) NULL
    )
    detail <- if (is.list(parsed) && !is.null(parsed$detail)) {
        if (is.character(parsed$detail)) {
            parsed$detail
        } else {
            as.character(jsonlite::toJSON(parsed$detail, auto_unbox = TRUE))
        }
    } else {
        text
    }
    substr(detail, 1L, 1000L)
}

#' Transport of a remote Gen-EpiX application
#'
#' @description
#' The counterpart of the Python `fastapp.Client`. It holds the connection
#' settings, the token source, the timeouts and the retry policy, and sends the
#' requests of the application clients. Use [create_client()] to create an
#' application client.
#' @section CRUD results:
#' `crud()` returns a value that depends on the operation of the command:
#'
#' | Operation | Value |
#' |---|---|
#' | `READ_ONE`, `CREATE_ONE`, `UPDATE_ONE` | One object of the model class |
#' | `READ_ALL`, `READ_SOME`, `CREATE_SOME`, `UPDATE_SOME` | A list of objects |
#' | `READ_ALL` with `query_filter` and `return_id` | A vector of IDs |
#' | `DELETE_ONE`, `DELETE_SOME` | One ID, or a vector of IDs |
#' | `DELETE_ALL` | `NULL` |
#'
#' A field that the request does not use must keep its default.
#' @export
BaseClient <- R6::R6Class(
    "BaseClient",
    public = list(
        #' @description Create the transport of an application.
        #' @param host Remote application host.
        #' @param port Remote application port, or `NULL`.
        #' @param protocol `HTTPS` or `HTTP`.
        #' @param default_route_prefix Path before each route.
        #' @param default_headers Named list of headers of each request.
        #' @param default_request_timeout Request timeout in seconds.
        #' @param ssl_cert_file CA certificate file to trust.
        #' @param disable_ssl_verification Whether to turn TLS verification off.
        #' @param retry_policy Optional [RetryPolicy]; without it nothing is retried.
        #' @param auth Optional token source, such as [ClientCredentialsAuth] or
        #'   [TokenProviderAuth].
        initialize = function(
            host = "localhost",
            port = NULL,
            protocol = "HTTPS",
            default_route_prefix = "/",
            default_headers = NULL,
            default_request_timeout = 5,
            ssl_cert_file = NULL,
            disable_ssl_verification = FALSE,
            retry_policy = NULL,
            auth = NULL
        ) {
            if (!is_single_string(host)) {
                stop("A non-empty host is required.", call. = FALSE)
            }
            protocol <- toupper(protocol)
            if (!protocol %in% c("HTTP", "HTTPS")) {
                stop("protocol must be HTTP or HTTPS.", call. = FALSE)
            }
            if (!is.null(retry_policy) && !inherits(retry_policy, "RetryPolicy")) {
                stop("retry_policy must be a RetryPolicy.", call. = FALSE)
            }
            if (!is.null(auth) && any(tolower(names(default_headers)) == "authorization")) {
                stop("auth cannot be combined with an Authorization default header.", call. = FALSE)
            }
            if (!is.null(ssl_cert_file) && !file.exists(ssl_cert_file)) {
                stop("SSL certificate file not found: ", ssl_cert_file, call. = FALSE)
            }
            private$.host <- host
            private$.port <- if (is.null(port)) NULL else as.integer(port)
            private$.protocol <- protocol
            private$route_prefix <- default_route_prefix
            private$default_headers <- as.list(default_headers)
            private$default_request_timeout <- default_request_timeout
            private$ssl_cert_file <- ssl_cert_file
            private$disable_ssl_verification <- disable_ssl_verification
            private$.retry_policy <- retry_policy
            private$auth <- auth
            private$timeouts <- list()
        },

        get_timeout = function(command_class) {
            name <- command_class_name(command_class)
            or_else(private$timeouts[[name]], private$default_request_timeout)
        },

        set_timeout = function(command_class, timeout_seconds) {
            if (!is.numeric(timeout_seconds) || length(timeout_seconds) != 1L ||
                is.na(timeout_seconds) || timeout_seconds <= 0) {
                stop("Timeout must be a positive number.", call. = FALSE)
            }
            private$timeouts[[command_class_name(command_class)]] <- timeout_seconds
            invisible(self)
        },

        crud = function(cmd) {
            if (!inherits(cmd, "GenepixCrudCommand")) {
                stop("cmd must be a CRUD command.", call. = FALSE)
            }
            route <- private$crud_routes[[cmd$class_id()]]
            if (is.null(route)) {
                stop(class(self)[[1L]], " has no route for ", class(cmd)[[1L]], ".", call. = FALSE)
            }
            request <- build_crud_request(cmd, route)
            response <- private$send_command(
                cmd, request$method, request$path, request$body, request$query
            )
            request$decode(response)
        },

        #' @description Print the client without secrets.
        #' @param ... Ignored.
        print = function(...) {
            cat("<", class(self)[[1L]], " ", self$host_url, ">\n", sep = "")
            invisible(self)
        }
    ),
    active = list(
        #' @field host Remote host name.
        host = function(value) {
            if (!missing(value)) stop("host is read-only.", call. = FALSE)
            private$.host
        },
        #' @field port Remote port, or `NULL`.
        port = function(value) {
            if (!missing(value)) stop("port is read-only.", call. = FALSE)
            private$.port
        },
        #' @field protocol `HTTP` or `HTTPS`.
        protocol = function(value) {
            if (!missing(value)) stop("protocol is read-only.", call. = FALSE)
            private$.protocol
        },
        #' @field host_url Base URL with protocol, host and port.
        host_url = function(value) {
            if (!missing(value)) stop("host_url is read-only.", call. = FALSE)
            port <- if (is.null(private$.port)) "" else paste0(":", private$.port)
            paste0(tolower(private$.protocol), "://", private$.host, port)
        },
        #' @field retry_policy Retry policy, or `NULL`.
        retry_policy = function(value) {
            if (!missing(value)) stop("retry_policy is read-only.", call. = FALSE)
            private$.retry_policy
        }
    ),
    private = list(
        .host = NULL,
        .port = NULL,
        .protocol = NULL,
        .retry_policy = NULL,
        route_prefix = NULL,
        default_headers = NULL,
        default_request_timeout = NULL,
        ssl_cert_file = NULL,
        disable_ssl_verification = NULL,
        auth = NULL,
        timeouts = NULL,
        crud_routes = NULL,

        send_command = function(cmd, method, path, body = NULL, query = list()) {
            private$send(class(cmd)[[1L]], method, path, body, query)
        },

        configure_tls = function(request) {
            if (private$.protocol != "HTTPS") {
                return(request)
            }
            if (private$disable_ssl_verification) {
                return(httr2::req_options(request, ssl_verifypeer = 0L, ssl_verifyhost = 0L))
            }
            if (!is.null(private$ssl_cert_file)) {
                return(httr2::req_options(
                    request, cainfo = normalizePath(private$ssl_cert_file, winslash = "/")
                ))
            }
            request
        },

        token = function() {
            private$auth$access_token(function(request) private$configure_tls(request))
        },

        build_request = function(method, path, query, headers) {
            request <- httr2::request(
                paste0(self$host_url, join_route(private$route_prefix, path))
            )
            request <- httr2::req_method(request, method)
            query <- query[!vapply(query, is.null, logical(1))]
            if (length(query) > 0L) {
                request <- do.call(
                    httr2::req_url_query,
                    c(list(request), lapply(query, format_query_value))
                )
            }
            if (length(headers) > 0L) {
                request <- do.call(httr2::req_headers, c(list(request), headers))
            }
            private$configure_tls(request)
        },

        auth_headers = function() {
            headers <- private$default_headers
            if (!is.null(private$auth)) {
                headers$Authorization <- paste("Bearer", private$token())
            }
            headers
        },

        # Send a request once and return the decoded JSON response.
        perform = function(command_name, method, path, body, query, timeout) {
            request <- private$build_request(method, path, query, private$auth_headers())
            if (!is.null(body)) {
                request <- httr2::req_body_json(
                    request, body, auto_unbox = TRUE, digits = NA, null = "null"
                )
            }
            request <- httr2::req_timeout(request, timeout)
            request <- httr2::req_error(request, is_error = function(response) FALSE)
            response <- tryCatch(
                httr2::req_perform(request),
                httr2_failure = function(error) {
                    stop_service_error(
                        sprintf(
                            "HTTP request error when handling remote command %s: %s",
                            command_name, conditionMessage(error)
                        ),
                        parent = error
                    )
                }
            )
            private$check_status(response, command_name)
            if (!httr2::resp_has_body(response)) {
                return(NULL)
            }
            tryCatch(
                jsonlite::fromJSON(httr2::resp_body_string(response), simplifyVector = FALSE),
                error = function(error) {
                    stop_service_error(
                        sprintf(
                            "Error when handling remote command %s: invalid JSON response",
                            command_name
                        ),
                        parent = error
                    )
                }
            )
        },

        check_status = function(response, command_name) {
            status <- httr2::resp_status(response)
            if (status < 400L) {
                return(invisible(NULL))
            }
            detail <- error_detail(response)
            message <- sprintf(
                "HTTP status %d error when handling remote command %s.", status, command_name
            )
            if (!is.null(detail)) {
                message <- paste(message, detail)
            }
            stop_remote_error(message, status_code = status, detail = detail)
        },

        # With a token provider, a 401 renews the token and repeats once.
        perform_authenticated = function(...) {
            if (is.null(private$auth) || !private$auth$retries_unauthorized) {
                return(private$perform(...))
            }
            result <- tryCatch(
                list(value = private$perform(...)),
                genepix_remote_error = function(error) {
                    if (error$status_code != 401L) {
                        stop(error)
                    }
                    NULL
                }
            )
            if (!is.null(result)) {
                return(result$value)
            }
            private$auth$invalidate()
            private$perform(...)
        },

        send = function(command_name, method, path, body = NULL, query = list()) {
            timeout <- self$get_timeout(command_name)
            policy <- private$.retry_policy
            if (is.null(policy)) {
                return(private$perform_authenticated(
                    command_name, method, path, body, query, timeout
                ))
            }
            waits <- policy$wait_schedule
            for (attempt in seq_len(length(waits) + 1L)) {
                result <- tryCatch(
                    list(value = private$perform_authenticated(
                        command_name, method, path, body, query, timeout
                    )),
                    error = identity
                )
                if (!inherits(result, "error")) {
                    return(result$value)
                }
                if (attempt > length(waits) || !policy$is_retryable(result)) {
                    stop(result)
                }
                message(sprintf(
                    "Retrying %s in %s seconds: %s",
                    command_name, waits[[attempt]], conditionMessage(result)
                ))
                Sys.sleep(waits[[attempt]])
            }
        },

        # Send a request and pass the response text on in chunks. A form is sent
        # without default and authorization headers.
        send_stream = function(command_name, method, path, body = NULL, form = NULL,
                               on_chunk = NULL) {
            headers <- if (is.null(form)) private$auth_headers() else list()
            request <- private$build_request(method, path, list(), headers)
            if (!is.null(form)) {
                request <- do.call(
                    httr2::req_body_form, c(list(request), form, list(.multi = "explode"))
                )
            } else if (!is.null(body)) {
                request <- httr2::req_body_json(
                    request, body, auto_unbox = TRUE, digits = NA, null = "null"
                )
            }
            request <- httr2::req_timeout(request, self$get_timeout(command_name))
            request <- httr2::req_error(request, is_error = function(response) FALSE)
            perform <- if (is.null(on_chunk)) httr2::req_perform else httr2::req_perform_connection
            response <- tryCatch(
                perform(request),
                httr2_failure = function(error) {
                    stop_service_error(
                        sprintf(
                            "HTTP request error when handling remote command %s: %s",
                            command_name, conditionMessage(error)
                        ),
                        parent = error
                    )
                }
            )
            if (is.null(on_chunk)) {
                private$check_status(response, command_name)
                if (!httr2::resp_has_body(response)) {
                    return("")
                }
                return(httr2::resp_body_string(response))
            }
            on.exit(close(response), add = TRUE)
            private$check_status(response, command_name)
            repeat {
                chunk <- httr2::resp_stream_raw(response, kb = 64)
                if (length(chunk) > 0L) {
                    on_chunk(rawToChar(chunk))
                } else if (httr2::resp_stream_is_complete(response)) {
                    break
                }
            }
            invisible(NULL)
        }
    )
)
