# Methods of the filters, by Python class. A value is missing when it is NULL or
# NA. Rows are named lists, named vectors or model objects.

in_values <- function(value, values) {
    any_of(as.list(values), function(x) {
        identical(x, value) || (is_missing_value(value) && is_missing_value(x))
    })
}

value_passes <- function(value, na_values) {
    if (is.null(na_values)) !is_missing_value(value) else !in_values(value, na_values)
}

row_has_key <- function(row, key) {
    if (inherits(row, "R6")) exists(key, envir = row) else key %in% names(row)
}

row_value <- function(row, key) {
    if (!row_has_key(row, key)) {
        return(NULL)
    }
    row[[key]]
}

require_key <- function(filter) {
    if (is.null(filter$key)) {
        stop("Key must be set to apply filter to a row.", call. = FALSE)
    }
}

is_composite_filter <- function(filter) identical(filter$class_id(), "common_CompositeFilter")

# The elements of a vector or list, keeping their class.
values_list <- function(values) lapply(seq_along(values), function(i) values[[i]])

# Strings compare by code point, as in Python.
is_less <- function(a, b) {
    if (is.character(a) && is.character(b)) {
        return(!identical(a, b) && identical(sort(c(a, b), method = "radix")[[1L]], a))
    }
    a < b
}

# The type of a value as far as comparisons are concerned. Python does not
# convert between these types, so the filters do not either.
value_kind <- function(value) {
    if (is.character(value) || is.factor(value)) {
        "string"
    } else if (inherits(value, "POSIXt")) {
        "datetime"
    } else if (inherits(value, "Date")) {
        "date"
    } else if (is.numeric(value) || is.logical(value)) {
        "number"
    } else {
        class(value)[[1L]]
    }
}

value_equals <- function(value, other) {
    value_kind(value) == value_kind(other) && isTRUE(value == other)
}

require_string <- function(filter, value) {
    if (value_kind(value) != "string") {
        stop(class(filter)[[1L]], " cannot match a ", value_kind(value), " value.", call. = FALSE)
    }
    as.character(value)
}

set_contains <- function(value, members) {
    length(value) == 1L && any_of(values_list(members), function(x) value_equals(value, x))
}

range_match <- function(filter, value) {
    lower <- filter$lower_bound
    upper <- filter$upper_bound
    if (!is.null(lower) && !is.null(upper) && lower == upper) {
        return(value_equals(value, lower))
    }
    for (bound in list(lower, upper)) {
        if (!is.null(bound) && value_kind(value) != value_kind(bound)) {
            stop(
                class(filter)[[1L]], " cannot compare a ", value_kind(value),
                " value with a ", value_kind(bound), " bound.",
                call. = FALSE
            )
        }
    }
    if (!is.null(lower)) {
        above <- if (filter$lower_bound_censor == ">=") {
            !is_less(value, lower)
        } else {
            is_less(lower, value)
        }
        if (!above) {
            return(FALSE)
        }
    }
    if (!is.null(upper)) {
        return(if (filter$upper_bound_censor == "<") {
            is_less(value, upper)
        } else {
            !is_less(upper, value)
        })
    }
    TRUE
}

# An ISO 8601 date or date and time, including ISO weeks, in UTC.
parse_iso <- function(text) {
    week <- regmatches(text, regexec("^([0-9]{4})-?W([0-9]{2})(-?([1-7]))?$", text))[[1L]]
    if (length(week) > 0L) {
        january <- as.Date(paste0(week[[2L]], "-01-04"))
        monday <- january - (as.integer(format(january, "%u")) - 1L)
        day <- if (nzchar(week[[5L]])) as.integer(week[[5L]]) - 1L else 0L
        date <- monday + 7L * (as.integer(week[[3L]]) - 1L) + day
        return(as.POSIXct(format(date), tz = "UTC"))
    }
    formats <- c(
        "^[0-9]{8}$" = "%Y%m%d",
        "^[0-9]{4}-[0-9]{2}-[0-9]{2}$" = "%Y-%m-%d",
        "^.{10}[T ][0-9]{2}$" = "%Y-%m-%dT%H",
        "^.{10}[T ][0-9]{2}:[0-9]{2}$" = "%Y-%m-%dT%H:%M",
        "^.{10}[T ][0-9]{2}:[0-9]{2}:[0-9]{2}(\\.[0-9]+)?$" = "%Y-%m-%dT%H:%M:%OS"
    )
    for (pattern in names(formats)) {
        if (grepl(pattern, text)) {
            result <- as.POSIXct(sub(" ", "T", text), format = formats[[pattern]], tz = "UTC")
            if (!is.na(result)) {
                return(result)
            }
        }
    }
    stop("Invalid ISO 8601 date: ", text, call. = FALSE)
}

add_months <- function(time, months) {
    as.POSIXct(format(seq(as.Date(time), by = paste(months, "months"), length.out = 2L)[[2L]]), tz = "UTC")
}

# The start and end of the period of a partial date.
partial_date_bounds <- function(value) {
    size <- nchar(value)
    if (size == 4L) {
        start <- parse_iso(paste0(value, "-01-01"))
        return(list(start = start, end = add_months(start, 12L)))
    }
    if (size == 7L) {
        if (grepl("Q", value, fixed = TRUE)) {
            month <- c("1" = "01", "2" = "04", "3" = "07", "4" = "10")[substring(value, size)]
            if (is.na(month)) {
                stop("Invalid partial-date quarter: ", value, call. = FALSE)
            }
            start <- parse_iso(paste0(substr(value, 1L, 4L), "-", month, "-01"))
            return(list(start = start, end = add_months(start, 3L)))
        }
        start <- parse_iso(paste0(value, "-01"))
        return(list(start = start, end = add_months(start, 1L)))
    }
    start <- parse_iso(value)
    seconds <- if (size == 8L && grepl("W", value, fixed = TRUE)) {
        7 * 86400
    } else {
        switch(as.character(size),
            "8" = 86400, "10" = 86400, "13" = 3600, "16" = 60, 1
        )
    }
    list(start = start, end = start + seconds)
}

partial_date_match <- function(filter, value) {
    period <- partial_date_bounds(value)
    if (!is.null(filter$lower_bound)) {
        lower <- partial_date_bounds(filter$lower_bound)
        limit <- if (filter$lower_bound_censor == ">=") lower$start else lower$end
        if (period$start < limit) {
            return(FALSE)
        }
    }
    if (!is.null(filter$upper_bound)) {
        upper <- partial_date_bounds(filter$upper_bound)
        limit <- if (filter$upper_bound_censor == "<") upper$start else upper$end
        if (period$end > limit) {
            return(FALSE)
        }
    }
    TRUE
}

combine_matches <- function(operator, matches) {
    switch(operator,
        AND = all(matches),
        OR = any(matches),
        NOT = !matches[[1L]],
        XOR = matches[[1L]] != matches[[2L]],
        NAND = !(matches[[1L]] && matches[[2L]]),
        NOR = !(matches[[1L]] || matches[[2L]]),
        XNOR = matches[[1L]] == matches[[2L]],
        IMPLIES = !matches[[1L]] || matches[[2L]],
        NIMPLIES = matches[[1L]] && !matches[[2L]],
        stop("Unsupported logical operator: ", operator, call. = FALSE)
    )
}

# Whether a value matches a filter, without its `invert` setting.
filter_match <- function(filter, value) {
    switch(class(filter)[[1L]],
        CompositeFilter = combine_matches(
            filter$operator,
            vapply(filter$filters, function(child) child$match_value(value), logical(1))
        ),
        ContainsStringFilter = grepl(filter$value, require_string(filter, value), fixed = TRUE),
        RegexFilter = grepl(
            paste0("^(?:", filter$pattern, ")"), require_string(filter, value), perl = TRUE
        ),
        StringSetFilter = if (filter$case_sensitive) {
            value_kind(value) == "string" && as.character(value) %in% filter$members
        } else {
            tolower(require_string(filter, value)) %in% tolower(filter$members)
        },
        UuidSetFilter = ,
        NumberSetFilter = ,
        HashableSetFilter = set_contains(value, filter$members),
        EqualsBooleanFilter = is.logical(value) && identical(as.logical(value), filter$value),
        EqualsStringFilter = ,
        EqualsUuidFilter = ,
        EqualsNumberFilter = ,
        EqualsFilter = length(value) == 1L &&
            is.character(value) == is.character(filter$value) && isTRUE(value == filter$value),
        PartialDateRangeFilter = partial_date_match(filter, require_string(filter, value)),
        RangeFilter = ,
        NumberRangeFilter = ,
        DateRangeFilter = ,
        DatetimeRangeFilter = isTRUE(range_match(filter, value)),
        ExistsFilter = ,
        NoFilter = TRUE,
        stop("Unsupported filter: ", class(filter)[[1L]], call. = FALSE)
    )
}

Filter_methods <- list(
    match_value = function(value, na_values = NULL, map_fn = NULL) {
        if (is.null(map_fn)) map_fn <- identity
        xor(value_passes(value, na_values) && filter_match(self, map_fn(value)), self$invert)
    },
    match_column = function(values, na_values = NULL, map_fn = NULL) {
        vapply(
            values_list(values), self$match_value, logical(1),
            na_values = na_values, map_fn = map_fn
        )
    },
    filter_column = function(values, na_values = NULL, map_fn = NULL) {
        values[self$match_column(values, na_values, map_fn)]
    },
    match_row = function(row, na_values = NULL, map_fn = NULL, is_model = inherits(row, "R6")) {
        require_key(self)
        if (is.null(map_fn)) map_fn <- identity
        value <- row_value(row, self$key)
        present <- is_model || row_has_key(row, self$key)
        xor(
            present && value_passes(value, na_values) && filter_match(self, map_fn(value)),
            self$invert
        )
    },
    match_rows = function(rows, na_values = NULL, map_fn = NULL, is_model = FALSE) {
        vapply(
            rows,
            function(row) self$match_row(row, na_values, map_fn, is_model || inherits(row, "R6")),
            logical(1)
        )
    },
    filter_rows = function(rows, na_values = NULL, map_fn = NULL, is_model = FALSE) {
        rows[self$match_rows(rows, na_values, map_fn, is_model)]
    },
    set_key = function(key) {
        self$key <- if (is.function(key)) key(self$key) else key
        invisible(self)
    },
    get_key = function() self$key
)

Filter_active <- list(
    is_composite = function(value) {
        if (!missing(value)) read_only()
        is_composite_filter(self)
    }
)

ExistsFilter_methods <- list(
    match_value = function(value, na_values = NULL, map_fn = NULL) {
        xor(value_passes(value, na_values), self$invert)
    },
    match_column = function(values, na_values = NULL, map_fn = NULL) {
        vapply(values_list(values), self$match_value, logical(1), na_values = na_values)
    },
    match_row = function(row, na_values = NULL, map_fn = NULL, is_model = inherits(row, "R6")) {
        require_key(self)
        present <- row_has_key(row, self$key)
        value <- if (present) row_value(row, self$key)
        xor(present && value_passes(value, na_values), self$invert)
    },
    match_rows = function(rows, na_values = NULL, map_fn = NULL, is_model = FALSE) {
        require_key(self)
        vapply(rows, function(row) self$match_row(row, na_values), logical(1))
    }
)

NoFilter_methods <- list(
    match_value = function(value, na_values = NULL, map_fn = NULL) !self$invert,
    match_column = function(values, na_values = NULL, map_fn = NULL) {
        rep(!self$invert, length(values))
    },
    filter_column = function(values, na_values = NULL, map_fn = NULL) {
        values[rep(!self$invert, length(values))]
    },
    match_row = function(row, na_values = NULL, map_fn = NULL, is_model = FALSE) !self$invert,
    match_rows = function(rows, na_values = NULL, map_fn = NULL, is_model = FALSE) {
        rep(!self$invert, length(rows))
    },
    filter_rows = function(rows, na_values = NULL, map_fn = NULL, is_model = FALSE) {
        rows[rep(!self$invert, length(rows))]
    }
)

composite_leaves_have_key <- function(filter) {
    all(vapply(filter$filters, function(child) {
        if (is_composite_filter(child)) {
            composite_leaves_have_key(child)
        } else {
            identical(child$class_id(), "common_NoFilter") || !is.null(child$key)
        }
    }, logical(1)))
}

# One mapping function per child filter, from a shared function, a named list by
# key or a list with one function per child.
child_map_functions <- function(filter, map_fn) {
    if (is.null(map_fn)) {
        return(rep(list(identity), length(filter$filters)))
    }
    if (is.function(map_fn)) {
        return(rep(list(map_fn), length(filter$filters)))
    }
    if (!is.null(names(map_fn))) {
        return(lapply(filter$filters, function(child) {
            key <- as.character(or_else(child$key, ""))
            if (key %in% names(map_fn)) map_fn[[key]] else identity
        }))
    }
    if (length(map_fn) != length(filter$filters)) {
        stop("map_fn must have the same length as the filters list.", call. = FALSE)
    }
    map_fn
}

# Whether the row has a value for each leaf of the child filter.
row_value_exists <- function(filter, row, na_values, is_model) {
    if (identical(filter$class_id(), "common_NoFilter")) {
        return(TRUE)
    }
    if (is_composite_filter(filter)) {
        return(all(vapply(
            filter$filters, row_value_exists, logical(1),
            row = row, na_values = na_values, is_model = is_model
        )))
    }
    (is_model || row_has_key(row, filter$key)) &&
        value_passes(row_value(row, filter$key), na_values)
}

composite_match_row <- function(filter, row, na_values, map_fn, is_model) {
    if (!composite_leaves_have_key(filter)) {
        stop("Key must be set for each filter to apply filter to a row.", call. = FALSE)
    }
    map_functions <- child_map_functions(filter, map_fn)
    matches <- vapply(seq_along(filter$filters), function(index) {
        child <- filter$filters[[index]]
        if (is_composite_filter(child)) {
            nested <- if (!is.null(map_fn) && is.null(names(map_fn)) && !is.function(map_fn)) {
                map_fn[[index]]
            } else {
                map_fn
            }
            return(child$match_row(row, map_fn = nested, is_model = is_model))
        }
        exists <- row_value_exists(child, row, na_values, is_model)
        match <- exists &&
            filter_match(child, map_functions[[index]](row_value(row, child$key)))
        xor(match, child$invert)
    }, logical(1))
    xor(combine_matches(filter$operator, matches), filter$invert)
}

composite_keys <- function(filter) {
    keys <- lapply(filter$filters, function(child) {
        if (is_composite_filter(child)) {
            composite_keys(child)
        } else if (!identical(child$class_id(), "common_NoFilter")) {
            list(child$key)
        }
    })
    unlist(keys, recursive = FALSE)
}

CompositeFilter_methods <- list(
    match_row = function(row, na_values = NULL, map_fn = NULL, is_model = inherits(row, "R6")) {
        composite_match_row(self, row, na_values, map_fn, is_model)
    },
    match_rows = function(rows, na_values = NULL, map_fn = NULL, is_model = FALSE) {
        vapply(
            rows,
            function(row) self$match_row(row, na_values, map_fn, is_model || inherits(row, "R6")),
            logical(1)
        )
    },
    filter_rows = function(rows, na_values = NULL, map_fn = NULL, is_model = FALSE) {
        rows[self$match_rows(rows, na_values, map_fn, is_model)]
    },
    get_depth = function() {
        depths <- vapply(
            Filter(is_composite_filter, self$filters),
            function(child) child$get_depth(), integer(1)
        )
        1L + max(0L, depths)
    },
    get_keys = function() unlist(composite_keys(self)),
    set_keys = function(key_map) {
        for (child in self$filters) {
            if (is_composite_filter(child)) {
                child$set_keys(key_map)
            } else if (is.function(key_map)) {
                child$set_key(key_map)
            } else if (!is.null(child$key) && as.character(child$key) %in% names(key_map)) {
                child$set_key(key_map[[as.character(child$key)]])
            }
        }
        invisible(self)
    }
)

PartialDateRangeFilter_static <- list(
    fromisoformat = function(datetime_str) parse_iso(datetime_str)
)
