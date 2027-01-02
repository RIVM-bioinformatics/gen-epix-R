# Base classes, field types and JSON coding of the generated domain classes.
# The generated files in R/generated-*.R build on these; this file must be
# collated before them.

genepix_classes <- new.env(parent = emptyenv())

class_by_name <- function(name) {
    generator <- genepix_classes[[name]]
    if (is.null(generator)) {
        stop("Unknown class: ", name, call. = FALSE)
    }
    generator
}

# Field types.
t_string <- list(kind = "string")
t_integer <- list(kind = "integer")
t_number <- list(kind = "number")
t_logical <- list(kind = "logical")
t_uuid <- list(kind = "uuid")
t_datetime <- list(kind = "datetime")
t_date <- list(kind = "date")
t_bytes <- list(kind = "bytes")
t_any <- list(kind = "any")
t_enum <- function(values, codes = NULL) list(kind = "enum", values = values, codes = codes)
t_literal <- function(...) list(kind = "literal", values = c(...))
t_model <- function(...) list(kind = "model", classes = c(...))
t_list <- function(item, set = FALSE, nullable = FALSE) {
    list(kind = "list", item = item, set = set, nullable = nullable)
}
t_dict <- function(value) list(kind = "dict", value = value)

field_spec <- function(
    type,
    optional = FALSE,
    required = FALSE,
    default = NULL,
    ge = NULL,
    gt = NULL,
    le = NULL,
    lt = NULL,
    min_length = NULL,
    max_length = NULL,
    json_string = FALSE
) {
    list(
        type = type, optional = optional, required = required, default = default,
        ge = ge, gt = gt, le = le, lt = lt, min_length = min_length,
        max_length = max_length, json_string = json_string
    )
}

invalid_field <- function(path, expected) {
    stop("Invalid value for ", path, ": ", expected, " is expected.", call. = FALSE)
}

new_uuid <- function() {
    bytes <- openssl::rand_bytes(16L)
    bytes[[7L]] <- as.raw(bitwOr(bitwAnd(as.integer(bytes[[7L]]), 0x0f), 0x40))
    bytes[[9L]] <- as.raw(bitwOr(bitwAnd(as.integer(bytes[[9L]]), 0x3f), 0x80))
    hex <- paste(format(bytes), collapse = "")
    paste(
        substring(hex, c(1L, 9L, 13L, 17L, 21L), c(8L, 12L, 16L, 20L, 32L)),
        collapse = "-"
    )
}

UUID_PATTERN <- "^[0-9a-fA-F]{8}-?[0-9a-fA-F]{4}-?[0-9a-fA-F]{4}-?[0-9a-fA-F]{4}-?[0-9a-fA-F]{12}$"

parse_datetime <- function(value, path) {
    text <- sub("Z$", "+0000", value)
    text <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", text)
    text <- sub(" ", "T", text, fixed = TRUE)
    format <- if (grepl("[+-][0-9]{4}$", text)) "%Y-%m-%dT%H:%M:%OS%z" else "%Y-%m-%dT%H:%M:%OS"
    result <- as.POSIXct(text, format = format, tz = "UTC")
    if (is.na(result)) {
        invalid_field(path, "an ISO 8601 date and time")
    }
    result
}

format_datetime <- function(value) {
    # %OS6 truncates, so round to whole microseconds first.
    microseconds <- round(as.numeric(value) * 1e6)
    seconds <- microseconds %/% 1e6
    fraction <- microseconds - seconds * 1e6
    text <- format(.POSIXct(seconds, tz = "UTC"), "%Y-%m-%dT%H:%M:%S", tz = "UTC")
    if (fraction > 0) {
        text <- paste0(text, sprintf(".%06.0f", fraction))
    }
    paste0(text, "Z")
}

is_scalar_of <- function(value, check) {
    length(value) == 1L && !is.list(value) && check(value) && !is.na(value)
}

coerce_value <- function(value, type, path) {
    switch(type$kind,
        string = {
            if (!is_scalar_of(value, is.character)) invalid_field(path, "a string")
            value
        },
        uuid = {
            if (!is_scalar_of(value, is.character) || !grepl(UUID_PATTERN, value)) {
                invalid_field(path, "a UUID")
            }
            value
        },
        integer = {
            if (!is_scalar_of(value, is.numeric) || value != round(value)) {
                invalid_field(path, "an integer")
            }
            if (abs(value) <= .Machine$integer.max) as.integer(value) else as.numeric(value)
        },
        number = {
            if (!is_scalar_of(value, is.numeric)) invalid_field(path, "a number")
            as.numeric(value)
        },
        logical = {
            if (!is_scalar_of(value, is.logical)) invalid_field(path, "TRUE or FALSE")
            value
        },
        datetime = {
            if (inherits(value, "POSIXct") && length(value) == 1L && !is.na(value)) {
                value
            } else if (is_scalar_of(value, is.character)) {
                parse_datetime(value, path)
            } else {
                invalid_field(path, "a POSIXct date and time")
            }
        },
        date = {
            if (inherits(value, "Date") && length(value) == 1L && !is.na(value)) {
                value
            } else if (is_scalar_of(value, is.character) &&
                grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", value)) {
                as.Date(value)
            } else {
                invalid_field(path, "a Date")
            }
        },
        bytes = {
            if (is.raw(value)) {
                value
            } else if (is_scalar_of(value, is.character)) {
                charToRaw(enc2utf8(value))
            } else {
                invalid_field(path, "a raw vector")
            }
        },
        enum = {
            if (!is.null(type$codes) && is_scalar_of(value, is.numeric)) {
                value <- type$values[match(value, type$codes)]
            }
            if (!is_scalar_of(value, is.character) || !value %in% type$values) {
                invalid_field(path, paste("one of", paste(type$values, collapse = ", ")))
            }
            value
        },
        literal = {
            if (length(value) != 1L || !value %in% type$values) {
                invalid_field(path, paste("one of", paste(type$values, collapse = ", ")))
            }
            value
        },
        model = coerce_model(value, type$classes, path),
        list = coerce_list(value, type, path),
        dict = coerce_dict(value, type, path),
        any = value,
        stop("Unknown field type: ", type$kind, call. = FALSE)
    )
}

SCALAR_KINDS <- c(
    "string", "uuid", "integer", "number", "logical", "enum", "literal"
)

coerce_model <- function(value, classes, path) {
    generators <- lapply(classes, class_by_name)
    if (inherits(value, "R6")) {
        if (!any(vapply(classes, function(name) identical(value$class_id(), name), logical(1)))) {
            invalid_field(path, paste("an object of", paste(classes, collapse = " or ")))
        }
        return(value)
    }
    if (!is.list(value) || (length(value) > 0L && is.null(names(value)))) {
        invalid_field(path, paste("an object of", paste(classes, collapse = " or ")))
    }
    if (length(classes) == 1L) {
        return(decode_object(generators[[1L]], value))
    }
    # A union: choose by the literal `type` field when the classes have one.
    if (!is.null(value[["type"]])) {
        for (generator in generators) {
            spec <- generator$field_specs[["type"]]
            if (!is.null(spec) && identical(spec$type$kind, "literal") &&
                value[["type"]] %in% spec$type$values) {
                return(decode_object(generator, value))
            }
        }
    }
    for (generator in generators) {
        result <- tryCatch(decode_object(generator, value), error = identity)
        if (!inherits(result, "error")) {
            return(result)
        }
    }
    invalid_field(path, paste("an object of", paste(classes, collapse = " or ")))
}

coerce_list <- function(value, type, path) {
    if (is.null(value)) {
        value <- list()
    }
    if (!is.vector(value) && !inherits(value, c("POSIXct", "Date"))) {
        invalid_field(path, "a vector or list")
    }
    items <- lapply(seq_along(value), function(index) {
        item <- value[[index]]
        if (inherits(value, c("POSIXct", "Date"))) item <- value[index]
        if (is.null(item) && type$item$kind == "any") {
            return(NULL)
        }
        if (isTRUE(type$nullable) && is_missing_value(item)) {
            return(NULL)
        }
        coerce_value(item, type$item, paste0(path, "[[", index, "]]"))
    })
    if (type$item$kind %in% SCALAR_KINDS) {
        items <- unlist_values(items, type$item$kind)
    }
    if (type$set) unique(items) else items
}

is_missing_value <- function(value) {
    is.null(value) || (length(value) == 1L && !is.list(value) && is.na(value))
}

# A typed vector of scalar values; NULL items become NA.
unlist_values <- function(items, kind) {
    if (length(items) == 0L) {
        return(switch(kind,
            integer = integer(), number = numeric(), logical = logical(), character()
        ))
    }
    missing_value <- switch(kind,
        integer = NA_integer_, number = NA_real_, logical = NA, NA_character_
    )
    unlist(
        lapply(items, function(item) if (is.null(item)) missing_value else item),
        use.names = FALSE
    )
}

coerce_dict <- function(value, type, path) {
    if (is.null(value) || length(value) == 0L) {
        value <- structure(list(), names = character())
    }
    if (!is.vector(value) || is.null(names(value)) || anyNA(names(value))) {
        invalid_field(path, "a named list or named vector")
    }
    keys <- names(value)
    items <- lapply(keys, function(key) {
        item <- value[[key]]
        # A NULL or NA value of a dictionary stays a missing value.
        if (is_missing_value(item)) {
            return(NULL)
        }
        coerce_value(item, type$value, paste0(path, "[[\"", key, "\"]]"))
    })
    if (type$value$kind %in% SCALAR_KINDS) {
        items <- unlist_values(items, type$value$kind)
    }
    names(items) <- keys
    items
}

check_limits <- function(value, spec, path) {
    if (is.numeric(value) && length(value) == 1L) {
        if (!is.null(spec$ge) && value < spec$ge) invalid_field(path, paste("at least", spec$ge))
        if (!is.null(spec$gt) && value <= spec$gt) invalid_field(path, paste("more than", spec$gt))
        if (!is.null(spec$le) && value > spec$le) invalid_field(path, paste("at most", spec$le))
        if (!is.null(spec$lt) && value >= spec$lt) invalid_field(path, paste("less than", spec$lt))
    }
    if (is.null(spec$min_length) && is.null(spec$max_length)) {
        return(invisible(NULL))
    }
    size <- if (spec$type$kind %in% c("string", "uuid")) nchar(value) else length(value)
    if (!is.null(spec$min_length) && size < spec$min_length) {
        invalid_field(path, paste("a length of at least", spec$min_length))
    }
    if (!is.null(spec$max_length) && size > spec$max_length) {
        invalid_field(path, paste("a length of at most", spec$max_length))
    }
    invisible(NULL)
}

default_value <- function(spec) {
    default <- spec$default
    if (is.list(default) && identical(default$factory, "uuid")) {
        return(new_uuid())
    }
    if (is.list(default) && identical(default$factory, "now")) {
        return(as.POSIXct(Sys.time(), tz = "UTC"))
    }
    if (is.list(default) && identical(default$factory, "empty")) {
        return(coerce_value(NULL, spec$type, "default"))
    }
    if (is.list(default) && identical(default$factory, "model")) {
        return(class_by_name(default$class)$new())
    }
    if (is.null(default)) NULL else coerce_value(default, spec$type, "default")
}

encode_value <- function(value, type) {
    if (is.null(value)) {
        return(NULL)
    }
    switch(type$kind,
        datetime = format_datetime(value),
        date = format(value, "%Y-%m-%d"),
        bytes = rawToChar(value),
        enum = if (is.null(type$codes)) value else type$codes[[match(value, type$values)]],
        model = if (inherits(value, "R6")) value$to_wire() else value,
        list = lapply(unname(as.list(value)), function(item) {
            if (is_missing_value(item)) NULL else encode_value(item, type$item)
        }),
        dict = {
            if (length(value) == 0L) {
                structure(list(), names = character())
            } else {
                items <- lapply(as.list(value), function(item) {
                    if (is_missing_value(item)) NULL else encode_value(item, type$value)
                })
                names(items) <- names(value)
                items
            }
        },
        any = encode_any(value),
        value
    )
}

# Values without a declared type: objects are encoded, other values kept.
encode_any <- function(value) {
    if (inherits(value, "R6")) {
        return(value$to_wire())
    }
    if (inherits(value, "POSIXct")) {
        return(format_datetime(value))
    }
    if (inherits(value, "Date")) {
        return(format(value, "%Y-%m-%d"))
    }
    if (is.list(value)) {
        return(lapply(value, encode_any))
    }
    value
}

copy_value <- function(value) {
    if (inherits(value, "R6")) {
        return(value$clone(deep = TRUE))
    }
    if (is.list(value)) {
        result <- lapply(value, copy_value)
        attributes(result) <- attributes(value)
        return(result)
    }
    value
}

plain_value <- function(value) {
    if (inherits(value, "R6")) {
        return(value$to_list())
    }
    if (is.list(value)) {
        result <- lapply(value, plain_value)
        attributes(result) <- attributes(value)
        return(result)
    }
    value
}

#' Build an object from parsed JSON. Unknown fields are ignored, as pydantic does.
#' @noRd
decode_object <- function(generator, data) {
    data <- as.list(data)
    known <- data[names(data) %in% names(generator$field_specs)]
    do.call(generator$new, known, quote = TRUE)
}

#' Base class of the domain objects
#'
#' @description
#' The classes of `casedb_model`, `seqdb_model`, `omopdb_model`,
#' `commondb_model` and their `_command` counterparts inherit from this class.
#' The field types are checked when an object is created, not on later changes.
#' @keywords internal
#' @export
GenepixModel <- R6::R6Class(
    "GenepixModel",
    public = list(
        #' @description Create an object; the fields are the arguments.
        #' @param ... Field values by name.
        initialize = function(...) {
            values <- list(...)
            specs <- private$.specs
            if (length(values) > 0L && (is.null(names(values)) || any(!nzchar(names(values))))) {
                stop("All arguments of ", class(self)[[1L]], " must be named.", call. = FALSE)
            }
            unknown <- setdiff(names(values), names(specs))
            if (length(unknown) > 0L) {
                stop(
                    class(self)[[1L]], " has no field ", paste(unknown, collapse = ", "), ".",
                    call. = FALSE
                )
            }
            for (name in names(specs)) {
                spec <- specs[[name]]
                path <- paste0(class(self)[[1L]], "$", name)
                if (!name %in% names(values)) {
                    if (spec$required) {
                        stop(path, " is required.", call. = FALSE)
                    }
                    self[[name]] <- default_value(spec)
                    next
                }
                value <- values[[name]]
                if (isTRUE(spec$json_string) && is_single_string(value)) {
                    value <- jsonlite::fromJSON(value, simplifyVector = FALSE)
                }
                if (is.null(value)) {
                    if (!spec$optional) {
                        invalid_field(path, "a value that is not NULL")
                    }
                    next
                }
                value <- coerce_value(value, spec$type, path)
                check_limits(value, spec, path)
                self[[name]] <- value
            }
        },

        #' @description The R name of the class.
        class_id = function() private$.class_id,

        #' @description The fields as a plain list, without R6 objects.
        to_list = function() {
            names <- names(private$.specs)
            stats::setNames(lapply(names, function(name) plain_value(self[[name]])), names)
        },

        #' @description The fields in the JSON form of the API.
        #' @param fields Names of the fields to encode; all when `NULL`.
        to_wire = function(fields = NULL) {
            result <- structure(list(), names = character())
            for (name in if (is.null(fields)) names(private$.specs) else fields) {
                spec <- private$.specs[[name]]
                value <- encode_value(self[[name]], spec$type)
                if (isTRUE(spec$json_string) && !is.null(value)) {
                    value <- as.character(jsonlite::toJSON(
                        value, auto_unbox = TRUE, null = "null", digits = NA
                    ))
                }
                result[name] <- list(value)
            }
            result
        },

        #' @description Whether another object has the same class and fields.
        #' @param other An object.
        equals = function(other) {
            inherits(other, "R6") && identical(class(self), class(other)) &&
                identical(self$to_list(), other$to_list())
        },

        #' @description Print the class and the fields.
        #' @param ... Ignored.
        print = function(...) {
            cat("<", class(self)[[1L]], ">\n", sep = "")
            utils::str(self$to_list(), max.level = 1L, give.attr = FALSE)
            invisible(self)
        }
    ),
    private = list(
        .specs = list(),
        .class_id = NULL,
        .constants = list(),
        deep_clone = function(name, value) copy_value(value)
    )
)

#' Create a class of the domain objects.
#'
#' @param classname Name of the Python class.
#' @param id Name of the R class, unique in the package.
#' @param fields Named list of field specifications.
#' @param methods Named list of methods, including those of Python parent classes.
#' @param active Named list of active bindings for computed fields and properties.
#' @param static Named list of static methods, set on the class itself.
#' @param class_methods Named list of class methods; each gets the class as its
#'   first argument.
#' @param constants Named list of Python class constants.
#' @param private_members Additional private members.
#' @noRd
genepix_class <- function(classname, id, fields = list(), methods = list(),
                          active = list(), static = list(), class_methods = list(),
                          constants = list(), private_members = list(),
                          inherit_class = NULL) {
    public <- stats::setNames(vector("list", length(fields)), names(fields))
    public <- c(public, methods)
    if (length(public) == 0L) {
        public <- NULL
    }
    generator <- R6::R6Class(
        classname,
        inherit = if (is.null(inherit_class)) GenepixModel else inherit_class,
        public = public,
        active = if (length(active) > 0L) active,
        private = c(
            list(.specs = fields, .class_id = id, .constants = constants),
            private_members
        ),
        parent_env = environment()
    )
    generator$field_specs <- fields
    generator$class_id <- id
    generator$constants <- constants
    for (name in names(static)) {
        generator[[name]] <- static[[name]]
    }
    for (name in names(class_methods)) {
        generator[[name]] <- bind_class(class_methods[[name]], generator)
    }
    genepix_classes[[id]] <- generator
    generator
}

bind_class <- function(method, generator) {
    force(method)
    force(generator)
    function(...) method(generator, ...)
}

#' Base class of the CRUD commands
#'
#' @description
#' A CRUD command names an operation on the objects of one model class. Pass it
#' to `client$crud()`.
#' @keywords internal
#' @export
GenepixCrudCommand <- R6::R6Class(
    "GenepixCrudCommand",
    inherit = GenepixModel,
    active = list(
        #' @field MODEL_CLASS Model class of the objects of the command.
        MODEL_CLASS = function(value) {
            if (!missing(value)) stop("MODEL_CLASS is read-only.", call. = FALSE)
            class_by_name(private$.model_id)
        }
    ),
    private = list(.model_id = NULL)
)
