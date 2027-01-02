# Condition classes, the R counterparts of the Python service exceptions.

genepix_condition <- function(message, class, parent = NULL, ...) {
    structure(
        class = c(class, "genepix_error", "error", "condition"),
        list(message = message, call = NULL, parent = parent, ...)
    )
}

stop_service_error <- function(message, parent = NULL) {
    stop(genepix_condition(message, "genepix_service_error", parent = parent))
}

stop_auth_error <- function(message, parent = NULL) {
    stop(genepix_condition(message, "genepix_auth_error", parent = parent))
}

stop_remote_error <- function(message, status_code, detail = NULL) {
    stop(genepix_condition(
        message,
        "genepix_remote_error",
        status_code = status_code,
        detail = detail
    ))
}

# Whether the condition, or any condition that caused it, has the class.
condition_chain_has <- function(condition, class) {
    while (!is.null(condition)) {
        if (inherits(condition, class)) {
            return(TRUE)
        }
        condition <- condition$parent
    }
    FALSE
}
