#' Retry settings for temporary errors
#'
#' @description
#' Network errors, such as timeouts and connection errors, are always retried.
#' HTTP errors are retried only for the listed status codes. The codes 401 and
#' 403 cannot be listed, because waiting does not solve an authentication
#' problem. A command is attempted `length(wait_schedule) + 1` times at most.
#'
#' @examples
#' RetryPolicy$new(retryable_status_codes = c(502, 503, 504), wait_schedule = c(10, 30))
#' @export
RetryPolicy <- R6::R6Class(
    "RetryPolicy",
    public = list(
        #' @field retryable_status_codes HTTP status codes that are retried.
        retryable_status_codes = NULL,
        #' @field wait_schedule Seconds to wait before each retry.
        wait_schedule = NULL,

        #' @description Create a retry policy.
        #' @param retryable_status_codes HTTP status codes that are retried.
        #' @param wait_schedule Seconds to wait before each retry.
        initialize = function(retryable_status_codes, wait_schedule) {
            codes <- as.integer(retryable_status_codes)
            if (any(codes %in% c(401L, 403L))) {
                stop(
                    "retryable_status_codes must not contain 401 or 403.",
                    call. = FALSE
                )
            }
            if (!is.numeric(wait_schedule) || anyNA(wait_schedule) || any(wait_schedule < 0)) {
                stop("wait_schedule must contain non-negative numbers.", call. = FALSE)
            }
            self$retryable_status_codes <- codes
            self$wait_schedule <- as.numeric(wait_schedule)
        },

        #' @description Return the HTTP status of a remote error, or `NULL`.
        #' @param error A condition.
        get_remote_http_status = function(error) {
            if (inherits(error, "genepix_remote_error")) error$status_code else NULL
        },

        #' @description Whether the error is a network or timeout error.
        #' @param error A condition.
        is_network_error = function(error) {
            condition_chain_has(error, "httr2_failure")
        },

        #' @description Whether the error is an authentication failure.
        #' @param error A condition.
        is_auth_failure = function(error) {
            condition_chain_has(error, "genepix_auth_error")
        },

        #' @description Whether the remote status of the error is in `status_codes`.
        #' @param error A condition.
        #' @param status_codes HTTP status codes.
        is_retryable_status = function(error, status_codes) {
            status <- self$get_remote_http_status(error)
            !self$is_auth_failure(error) && !is.null(status) &&
                !status %in% c(401L, 403L) && status %in% status_codes
        },

        #' @description Whether the error is temporary according to this policy.
        #' @param error A condition.
        is_retryable = function(error) {
            self$is_network_error(error) ||
                self$is_retryable_status(error, self$retryable_status_codes)
        }
    )
)
