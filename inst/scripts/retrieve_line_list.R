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

# All visible cases of a case type, or those that match a content filter, as a
# data frame with the columns case_id, timed_at (the case date), count and one
# column per column of the case type, named by the column code.
#
# filter is a filter of casedb_model, such as an EqualsStringFilter or a
# CompositeFilter, with column IDs as keys. The representations say how
# concept, region and organization columns are shown: "CODE", "NAME" or "ID".
# A value that has no match, for example because you may not see it, stays an ID.
retrieve_line_list <- function(
    casedb_client,
    case_type_id,
    filter = NULL,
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

    case_type <- casedb_client$retrieve_complete_case_type(
        casedb_command$RetrieveCompleteCaseTypeCommand$new(case_type_id = case_type_id)
    )
    # In the order of the case type, followed by any column without an order.
    col_ids <- union(
        intersect(unlist(case_type$ordered_col_ids), names(case_type$cols)),
        names(case_type$cols)
    )
    cases <- retrieve_cases(casedb_client, case_type_id, filter)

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
    data.frame(columns, check.names = FALSE)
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

# All visible cases that match the filter. The server limits the number of cases
# of one query and of one retrieval by ID, so a truncated query is split by case
# date and the cases of each part are retrieved separately.
retrieve_cases <- function(casedb_client, case_type_id, filter) {
    if (!is.null(filter) && filter$class_id() != "common_CompositeFilter") {
        filter <- casedb_model$CompositeFilter$new(operator = "AND", filters = list(filter))
    }

    query <- function(lower, upper) {
        date_filter <- if (!is.null(lower)) {
            casedb_model$DatetimeRangeFilter$new(
                lower_bound = lower, upper_bound = upper,
                lower_bound_censor = ">=", upper_bound_censor = "<"
            )
        }
        casedb_client$retrieve_cases_by_query(
            casedb_command$RetrieveCasesByQueryCommand$new(
                case_query = casedb_model$CaseQuery$new(
                    case_type_id = case_type_id,
                    filter = filter,
                    datetime_range_filter = date_filter
                )
            )
        )
    }

    retrieve_by_id <- function(case_ids) {
        cases <- list()
        # Cases that stand for several cases count more than once towards the
        # limit, so the server can return fewer cases than requested.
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

    retrieve_range <- function(lower, upper) {
        result <- query(lower, upper)
        if (!result$is_max_results_exceeded) {
            return(retrieve_by_id(unlist(result$case_ids)))
        }
        if (is.null(lower)) {
            lower <- as.POSIXct("1000-01-01", tz = "UTC")
            upper <- as.POSIXct("9999-01-01", tz = "UTC")
        }
        half <- floor((as.numeric(upper) - as.numeric(lower)) / 2)
        if (half < 1) {
            stop(
                "More cases have the date ", format(lower, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                " than one query returns, so the line list would be incomplete.",
                call. = FALSE
            )
        }
        middle <- lower + half
        c(retrieve_range(lower, middle), retrieve_range(middle, upper))
    }

    retrieve_range(NULL, NULL)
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
