# Methods of the ETL results and of the common models, by Python class.

add_log <- function(result, severity, code, message, source, target) {
    item <- common_LogItem$new(
        code = code, message = message, severity = severity,
        source = source, target = target
    )
    result$logs <- c(result$logs, list(item))
}

logs_with <- function(result, severity) {
    Filter(function(x) x$severity == severity, result$logs)
}

ResultStatusMixin_methods <- list(
    add_info = function(code, message, source = NULL, target = NULL) {
        add_log(self, "INFO", code, message, source, target)
        invisible(NULL)
    },
    has_log_code = function(code) {
        any_of(self$logs, function(x) identical(x$code, code))
    },
    is_completed = function() self$has_log_code(private$.constants$COMPLETED_CODE),
    is_failed = function() identical(self$status, "FAILED"),
    is_mixed = function() identical(self$status, "MIXED"),
    is_pending = function() identical(self$status, "PENDING"),
    is_success = function() identical(self$status, "SUCCESS"),
    is_unsuccessful = function() self$status %in% c("FAILED", "MIXED"),
    set_completed = function() {
        self$add_info(
            private$.constants$COMPLETED_CODE, private$.constants$COMPLETED_MESSAGE
        )
        if (self$status == "PENDING") self$status <- "SUCCESS"
        invisible(NULL)
    },
    set_failed = function() {
        self$status <- "FAILED"
        invisible(NULL)
    },
    set_mixed = function() {
        self$status <- "MIXED"
        invisible(NULL)
    },
    set_success = function() {
        self$status <- "SUCCESS"
        invisible(NULL)
    }
)

Result_methods <- list(
    add_error = function(code, message, source = NULL, target = NULL) {
        add_log(self, "ERROR", code, message, source, target)
        self$set_failed()
    },
    add_logs = function(upload_log_items) {
        items <- if (inherits(upload_log_items, "R6")) {
            list(upload_log_items)
        } else {
            upload_log_items
        }
        self$logs <- c(self$logs, items)
        if (any_of(items, function(x) x$severity == "ERROR")) self$status <- "FAILED"
        invisible(NULL)
    },
    add_warning = function(code, message, source = NULL, target = NULL) {
        add_log(self, "WARN", code, message, source, target)
        invisible(NULL)
    },
    get_errors = function() logs_with(self, "ERROR"),
    get_infos = function() logs_with(self, "INFO"),
    get_warnings = function() logs_with(self, "WARN"),
    has_errors = function() length(logs_with(self, "ERROR")) > 0L,
    has_infos = function() length(logs_with(self, "INFO")) > 0L,
    has_warnings = function() length(logs_with(self, "WARN")) > 0L
)

ModelNoId_methods <- list(
    set_created = function(user_id) {
        now <- utc_now()
        self$modified_at <- now
        self$modified_by <- user_id
        self$created_at <- now
        invisible(NULL)
    },
    set_modified = function(user_id) {
        self$modified_at <- utc_now()
        self$modified_by <- user_id
        invisible(NULL)
    }
)

User_methods <- list(
    get_key = function() self$key
)

PERMISSION_ORDER <- c(EXECUTE = 0L, CREATE = 1L, READ = 2L, UPDATE = 3L, DELETE = 4L)

Permission_active <- list(
    name = function(value) {
        if (!missing(value)) read_only()
        paste0(self$command_name, "_", self$permission_type)
    },
    sort_key = function(value) {
        if (!missing(value)) read_only()
        list(self$command_name, PERMISSION_ORDER[[self$permission_type]])
    }
)
