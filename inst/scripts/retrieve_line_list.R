#!/usr/bin/env Rscript

# Retrieve all visible cases of a case type as a line list and save the data
# frame as an RDS file.
#
# Usage: Rscript retrieve_line_list.R <case-type-id> <output-rds>
#
# The connection settings come from the CASEDB_* environment variables or a
# .env file. The token is GEN_EPIX_ACCESS_TOKEN, a .token.casedb file, or a
# browser login at GEN_EPIX_LOGIN_URL; without these, the client credentials.
#
# source() this file to use retrieve_line_list() in your own code.

library(genepixR)

# All visible cases of a case type, or those that match a case query, as a data
# frame with the columns case_id, timed_at (the case date), count and one column
# per column of the case type, named by the column code.
#
# case_query is a casedb_model$CaseQuery, which can select cases with a content
# filter, case sets and a range of case dates. Its case_type_id must be
# case_type_id. The representations say how concept, region and organization
# columns are shown: "CODE", "NAME" or "ID". A value that has no match, for
# example because you may not see it, stays an ID. Attributes such as col.id
# describe the columns; see add_col_attributes().
retrieve_line_list <- function(
    casedb_client,
    case_type_id,
    case_query = NULL,
    concept_representation = "CODE",
    region_representation = "CODE",
    organization_representation = "CODE"
) {
    representations <- list(
        concept = concept_representation,
        region = region_representation,
        organization = organization_representation
    )
    for (kind in names(representations)) {
        value <- representations[[kind]]
        if (length(value) != 1L || !value %in% c("ID", "CODE", "NAME")) {
            stop(kind, "_representation must be ID, CODE or NAME.", call. = FALSE)
        }
    }
    if (is.null(case_query)) {
        case_query <- casedb_model$CaseQuery$new(case_type_id = case_type_id)
    } else if (!inherits(case_query, "CaseQuery")) {
        stop("case_query must be a casedb_model$CaseQuery.", call. = FALSE)
    } else if (!identical(tolower(case_query$case_type_id), tolower(case_type_id))) {
        stop("case_query$case_type_id must be equal to case_type_id.", call. = FALSE)
    }

    case_type <- casedb_client$retrieve_complete_case_type(
        casedb_command$RetrieveCompleteCaseTypeCommand$new(case_type_id = case_type_id)
    )
    # In the order of the case type, followed by any column without an order.
    col_ids <- union(
        intersect(unlist(case_type$ordered_col_ids), names(case_type$cols)),
        names(case_type$cols)
    )
    # A query returns no more case IDs than one retrieval by ID accepts.
    cases <- unlist(
        lapply(
            query_case_ids(casedb_client, case_query),
            retrieve_cases_by_ids,
            casedb_client = casedb_client,
            case_type_id = case_type_id
        ),
        recursive = FALSE
    )

    values <- lapply(col_ids, function(col_id) {
        vapply(cases, content_value, "", col_id = col_id)
    })
    kinds <- vapply(col_ids, function(col_id) {
        col_kind(case_type$ref_cols[[case_type$cols[[col_id]]$ref_col_id]]$col_type)
    }, "")
    for (kind in unique(kinds[!is.na(kinds)])) {
        if (representations[[kind]] != "ID") {
            lookup <- representation_lookup(casedb_client, kind, representations[[kind]])
            for (index in which(kinds == kind)) {
                found <- unname(lookup[values[[index]]])
                values[[index]] <- ifelse(is.na(found), values[[index]], found)
            }
        }
    }

    columns <- c(
        list(
            vapply(cases, function(case) case$id, ""),
            .POSIXct(vapply(cases, function(case) as.numeric(case$timed_at), 0), tz = "UTC"),
            vapply(cases, function(case) as.integer(case$count), 0L)
        ),
        values
    )
    codes <- vapply(col_ids, function(col_id) case_type$cols[[col_id]]$code, "")
    names(columns) <- make.unique(c("case_id", "timed_at", "count", unname(codes)))
    add_col_attributes(data.frame(columns, check.names = FALSE), case_type$cols[col_ids])
}

# Sets an attribute col.<field> for every scalar field of the columns, such as
# col.id and col.label. Each attribute has one value per column of the data frame,
# named by the column, with NA for case_id, timed_at and count.
add_col_attributes <- function(line_list, cols) {
    missing_values <- list(
        uuid = NA_character_, string = NA_character_, integer = NA_integer_,
        number = NA_real_, logical = NA, datetime = .POSIXct(NA_real_, tz = "UTC")
    )
    specs <- casedb_model$Col$field_specs
    for (field in names(specs)) {
        missing_value <- missing_values[[specs[[field]]$type$kind]]
        if (!is.null(missing_value)) {
            values <- c(
                vector("list", ncol(line_list) - length(cols)),
                lapply(cols, function(col) col[[field]])
            )
            values <- do.call(c, lapply(values, function(value) {
                if (is.null(value)) missing_value else value
            }))
            names(values) <- names(line_list)
            attr(line_list, paste0("col.", field)) <- values
        }
    }
    line_list
}

content_value <- function(case, col_id) {
    value <- if (col_id %in% names(case$content)) case$content[[col_id]]
    if (is.null(value)) NA_character_ else as.character(value)
}

# Which kind of object the values of a column type refer to, if any.
col_kind <- function(col_type) {
    switch(col_type,
        NOMINAL = ,
        ORDINAL = ,
        INTERVAL = "concept",
        GEO_REGION = "region",
        ORGANIZATION = "organization",
        NA_character_
    )
}

# The code or name of every object of a kind, by its ID.
representation_lookup <- function(casedb_client, kind, representation) {
    command <- switch(kind,
        concept = casedb_command$ConceptCrudCommand,
        region = casedb_command$RegionCrudCommand,
        organization = casedb_command$OrganizationCrudCommand
    )
    objects <- casedb_client$crud(command$new(operation = "READ_ALL"))
    labels <- vapply(objects, function(object) {
        # A concept need not have a name.
        label <- if (representation == "NAME") object$name
        if (is.null(label)) object$code else label
    }, "")
    names(labels) <- vapply(objects, function(object) object$id, "")
    labels
}

# The IDs of the cases that match a query, in parts of at most as many IDs as one
# query returns. A truncated query is split into queries on parts of its range of
# case dates.
query_case_ids <- function(casedb_client, case_query) {
    result <- casedb_client$retrieve_cases_by_query(
        casedb_command$RetrieveCasesByQueryCommand$new(case_query = case_query)
    )
    if (!result$is_max_results_exceeded) {
        return(list(unlist(result$case_ids)))
    }
    unlist(
        lapply(split_case_query(case_query), query_case_ids, casedb_client = casedb_client),
        recursive = FALSE
    )
}

# Two queries that together select the cases of a query, by case date. An
# inverted date range is first replaced by the ranges on either side of it.
split_case_query <- function(case_query) {
    range <- case_query$datetime_range_filter
    if (isTRUE(range$invert)) {
        opposite <- c(">=" = "<", ">" = "<=", "<" = ">=", "<=" = ">")
        below <- if (!is.null(range$lower_bound)) {
            with_date_range(case_query,
                upper_bound = range$lower_bound,
                upper_bound_censor = opposite[[range$lower_bound_censor]]
            )
        }
        above <- if (!is.null(range$upper_bound)) {
            with_date_range(case_query,
                lower_bound = range$upper_bound,
                lower_bound_censor = opposite[[range$upper_bound_censor]]
            )
        }
        return(c(below, above))
    }

    lower <- range$lower_bound
    upper <- range$upper_bound
    # An open end of the range only counts towards the middle; it stays open.
    start <- if (is.null(lower)) as.POSIXct("1000-01-01", tz = "UTC") else lower
    end <- if (is.null(upper)) as.POSIXct("9999-01-01", tz = "UTC") else upper
    half <- floor((as.numeric(end) - as.numeric(start)) / 2)
    if (half < 1) {
        stop(
            "More cases have the date ", format(start, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
            " than one query returns, so the line list would be incomplete.",
            call. = FALSE
        )
    }
    middle <- start + half
    list(
        with_date_range(case_query,
            lower_bound = lower,
            lower_bound_censor = if (is.null(range)) ">=" else range$lower_bound_censor,
            upper_bound = middle,
            upper_bound_censor = "<"
        ),
        with_date_range(case_query,
            lower_bound = middle,
            lower_bound_censor = ">=",
            upper_bound = upper,
            upper_bound_censor = if (is.null(range)) "<" else range$upper_bound_censor
        )
    )
}

# A copy of a query with another range of case dates.
with_date_range <- function(case_query, ...) {
    part <- case_query$clone(deep = TRUE)
    part$datetime_range_filter <- casedb_model$DatetimeRangeFilter$new(
        key = case_query$datetime_range_filter$key, ...
    )
    part
}

retrieve_cases_by_ids <- function(case_ids, casedb_client, case_type_id) {
    cases <- list()
    # Cases that stand for several cases count more than once towards the limit,
    # so the server can return fewer cases than requested.
    while (length(case_ids) > 0L) {
        found <- casedb_client$retrieve_cases_by_id(
            casedb_command$RetrieveCasesByIdCommand$new(
                case_type_id = case_type_id, case_ids = as.list(case_ids)
            )
        )
        if (length(found) == 0L) {
            stop("The server did not return ", length(case_ids), " cases.", call. = FALSE)
        }
        cases <- c(cases, found)
        case_ids <- setdiff(case_ids, vapply(found, function(case) case$id, ""))
    }
    cases
}

main <- function(args = commandArgs(trailingOnly = TRUE)) {
    if (length(args) != 2L) {
        stop("Usage: Rscript retrieve_line_list.R <case-type-id> <output-rds>", call. = FALSE)
    }

    token <- resolve_token(Sys.getenv("GEN_EPIX_ACCESS_TOKEN"), NULL, "casedb")
    login_url <- Sys.getenv("GEN_EPIX_LOGIN_URL")
    token_provider <- if (is.null(token) && nzchar(login_url)) browser_token_provider(login_url)
    client <- create_client("casedb", token = token, token_provider = token_provider)

    line_list <- retrieve_line_list(client, args[[1L]])
    saveRDS(line_list, args[[2L]])
    cat("Retrieved", nrow(line_list), "cases to", args[[2L]], "\n")
}

# Not run when the file is sourced.
if (sys.nframe() == 0L) {
    main()
}
