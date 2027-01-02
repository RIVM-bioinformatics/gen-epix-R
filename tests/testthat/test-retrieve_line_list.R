line_list_script <- function() {
    script <- system.file("scripts", "retrieve_line_list.R", package = "genepixR")
    skip_if(!nzchar(script), "genepixR is not installed")
    environment <- new.env()
    sys.source(script, envir = environment)
    environment
}

CASE_TYPE <- list(
    ordered_col_ids = list("c-concept", "c-region", "c-org", "c-text"),
    cols = list(
        "c-text" = list(id = "c-text", ref_col_id = "r-text", code = "Text", rank = 4L),
        "c-org" = list(id = "c-org", ref_col_id = "r-org", code = "Lab", rank = 3L),
        "c-region" = list(
            id = "c-region", ref_col_id = "r-region", code = "Region", rank = 2L,
            min_value = 1.5, min_datetime = as.POSIXct("2020-01-01", tz = "UTC")
        ),
        "c-concept" = list(
            id = "c-concept", ref_col_id = "r-concept", code = "Sex", rank = 1L,
            label = "Sex of the host", tree_algorithm_codes = list("SLINK")
        )
    ),
    ref_cols = list(
        "r-text" = list(col_type = "TEXT"),
        "r-org" = list(col_type = "ORGANIZATION"),
        "r-region" = list(col_type = "GEO_REGION"),
        "r-concept" = list(col_type = "NOMINAL")
    )
)

CONCEPT_ID <- "00000000-0000-4000-8000-00000000000a"
REGION_ID <- "00000000-0000-4000-8000-00000000000b"
ORGANIZATION_ID <- "00000000-0000-4000-8000-00000000000c"

case_id <- function(i) sprintf("00000000-0000-4000-8000-%012d", i)

line_case <- function(i, timed_at, content = list(), count = 1L) {
    casedb_model$Case$new(
        id = case_id(i), case_type_id = ID, created_in_data_collection_id = ID,
        timed_at = timed_at, content = content, count = count
    )
}

# A client with the methods that the line list uses. It returns at most
# max_results cases per query and by_id_limit cases per retrieval by ID.
fake_client <- function(cases, max_results = 1000L, by_id_limit = Inf) {
    log <- new.env()
    log$queries <- list()
    log$by_id <- list()
    log$lookups <- character()
    ids <- vapply(cases, function(case) case$id, "")
    list(
        log = log,
        retrieve_complete_case_type = function(cmd) CASE_TYPE,
        retrieve_cases_by_query = function(cmd) {
            query <- cmd$case_query
            log$queries <- c(log$queries, list(query))
            range <- query$datetime_range_filter
            matching <- ids[vapply(cases, function(case) {
                is.null(range) || range$match_value(case$timed_at)
            }, logical(1))]
            list(
                case_ids = as.list(utils::head(matching, max_results)),
                is_max_results_exceeded = length(matching) > max_results
            )
        },
        retrieve_cases_by_id = function(cmd) {
            requested <- unlist(cmd$case_ids)
            log$by_id <- c(log$by_id, list(requested))
            cases[match(utils::head(requested, by_id_limit), ids)]
        },
        crud = function(cmd) {
            log$lookups <- c(log$lookups, cmd$class_id())
            switch(cmd$class_id(),
                casedb_ConceptCrudCommand = list(list(id = CONCEPT_ID, code = "F", name = NULL)),
                casedb_RegionCrudCommand = list(
                    list(id = REGION_ID, code = "NL", name = "Netherlands")
                ),
                commondb_OrganizationCrudCommand = list(
                    list(id = ORGANIZATION_ID, code = "LAB1", name = "Lab one")
                )
            )
        }
    )
}

content <- list(
    "c-concept" = CONCEPT_ID, "c-region" = REGION_ID, "c-org" = ORGANIZATION_ID,
    "c-text" = "free"
)

test_that("concept, region and organization values are shown by code by default", {
    script <- line_list_script()
    client <- fake_client(list(
        line_case(1, "2024-03-01T00:00:00Z", content, count = 2L),
        line_case(2, "2024-03-02T00:00:00Z", list("c-region" = ID))
    ))

    result <- script$retrieve_line_list(client, ID)

    expect_equal(names(result), c("case_id", "timed_at", "count", "Sex", "Region", "Lab", "Text"))
    expect_equal(result$case_id, c(case_id(1), case_id(2)))
    expect_equal(format(result$timed_at, "%Y-%m-%d"), c("2024-03-01", "2024-03-02"))
    expect_equal(result$count, c(2L, 1L))
    expect_equal(result$Sex, c("F", NA))
    # A region without a match keeps its ID.
    expect_equal(result$Region, c("NL", ID))
    expect_equal(result$Lab, c("LAB1", NA))
    expect_equal(result$Text, c("free", NA))
})

test_that("scalar column fields are attached as attributes", {
    script <- line_list_script()
    columns <- c("case_id", "timed_at", "count", "Sex", "Region", "Lab", "Text")
    per_column <- function(values) stats::setNames(values, columns)

    result <- script$retrieve_line_list(
        fake_client(list(line_case(1, "2024-03-01T00:00:00Z", content))), ID
    )

    expect_equal(
        attr(result, "col.id"),
        per_column(c(NA, NA, NA, "c-concept", "c-region", "c-org", "c-text"))
    )
    expect_identical(attr(result, "col.rank"), per_column(c(NA, NA, NA, 1L, 2L, 3L, 4L)))
    expect_identical(attr(result, "col.min_value"), per_column(c(NA, NA, NA, NA, 1.5, NA, NA)))
    min_datetime <- attr(result, "col.min_datetime")
    expect_s3_class(min_datetime, "POSIXct")
    expect_equal(which(!is.na(min_datetime)), c(Region = 5L))
    expect_equal(attr(result, "col.label")[["Sex"]], "Sex of the host")
    expect_setequal(
        grep("^col\\.", names(attributes(result)), value = TRUE),
        paste0("col.", c(
            "created_at", "modified_at", "modified_by", "id", "case_type_id", "dim_id",
            "ref_col_id", "code", "rank", "label", "description", "min_value", "max_value",
            "min_datetime", "max_datetime", "min_length", "max_length", "pattern",
            "ncbi_taxid", "genetic_sequence_col_id"
        ))
    )
    empty <- script$retrieve_line_list(fake_client(list()), ID)
    expect_equal(attr(empty, "col.code"), per_column(c(NA, NA, NA, columns[4:7])))
})

test_that("each representation can be chosen separately", {
    script <- line_list_script()
    client <- fake_client(list(line_case(1, "2024-03-01T00:00:00Z", content)))

    result <- script$retrieve_line_list(
        client, ID,
        concept_representation = "NAME",
        region_representation = "NAME",
        organization_representation = "ID"
    )

    # The concept has no name, so its code is shown.
    expect_equal(c(result$Sex, result$Region, result$Lab), c("F", "Netherlands", ORGANIZATION_ID))
    expect_equal(client$log$lookups, c("casedb_ConceptCrudCommand", "casedb_RegionCrudCommand"))
    expect_error(
        script$retrieve_line_list(client, ID, region_representation = "code"),
        "region_representation must be ID, CODE or NAME"
    )
})

test_that("a truncated query is split until every case is retrieved once", {
    script <- line_list_script()
    dates <- c(
        "2019-01-01T00:00:00Z", "2024-03-01T00:00:00Z", "2024-03-01T00:00:00Z",
        "2024-03-01T00:00:01Z", "2024-03-02T00:00:00Z", "2024-12-31T00:00:00Z"
    )
    cases <- lapply(seq_along(dates), function(i) line_case(i, dates[[i]]))
    client <- fake_client(cases, max_results = 2L, by_id_limit = 1L)

    result <- script$retrieve_line_list(client, ID)

    expect_equal(sort(result$case_id), case_id(seq_along(dates)))
    expect_null(client$log$queries[[1L]]$datetime_range_filter)
    expect_true(all(lengths(client$log$by_id) <= 2L))
})

test_that("a truncated query is split within its range of case dates", {
    script <- line_list_script()
    dates <- c(
        "2023-12-31T00:00:00Z", "2024-01-01T00:00:00Z", "2024-01-02T00:00:00Z",
        "2024-01-03T00:00:00Z", "2024-02-01T00:00:00Z", "2024-02-02T00:00:00Z"
    )
    cases <- lapply(seq_along(dates), function(i) line_case(i, dates[[i]]))
    client <- fake_client(cases, max_results = 1L)
    case_query <- casedb_model$CaseQuery$new(
        case_type_id = ID,
        case_set_ids = list(ID),
        filter = casedb_model$CompositeFilter$new(operator = "AND", filters = list(
            casedb_model$EqualsStringFilter$new(key = "c-text", value = "free")
        )),
        datetime_range_filter = casedb_model$DatetimeRangeFilter$new(
            lower_bound = "2024-01-01T00:00:00Z", upper_bound = "2024-02-01T00:00:00Z",
            upper_bound_censor = "<="
        )
    )
    original <- case_query$clone(deep = TRUE)

    result <- script$retrieve_line_list(client, ID, case_query = case_query)

    expect_equal(sort(result$case_id), case_id(2:5))
    expect_true(case_query$equals(original))
    for (query in client$log$queries) {
        range <- query$datetime_range_filter
        expect_gte(range$lower_bound, original$datetime_range_filter$lower_bound)
        expect_lte(range$upper_bound, original$datetime_range_filter$upper_bound)
        expect_equal(query$case_set_ids, original$case_set_ids)
        expect_equal(query$filter$filters[[1L]]$value, "free")
    }
})

test_that("a truncated query with an inverted date range is split around it", {
    script <- line_list_script()
    dates <- c(
        "2023-12-30T00:00:00Z", "2023-12-31T00:00:00Z", "2024-01-15T00:00:00Z",
        "2024-02-01T00:00:00Z", "2024-03-01T00:00:00Z"
    )
    cases <- lapply(seq_along(dates), function(i) line_case(i, dates[[i]]))
    case_query <- casedb_model$CaseQuery$new(
        case_type_id = ID,
        datetime_range_filter = casedb_model$DatetimeRangeFilter$new(
            lower_bound = "2024-01-01T00:00:00Z", upper_bound = "2024-02-01T00:00:00Z",
            invert = TRUE
        )
    )

    result <- script$retrieve_line_list(
        fake_client(cases, max_results = 1L), ID, case_query = case_query
    )

    expect_equal(sort(result$case_id), case_id(c(1L, 2L, 4L, 5L)))
})

test_that("more cases on one date than a query returns give an error", {
    script <- line_list_script()
    cases <- lapply(1:3, function(i) line_case(i, "2024-03-01T00:00:00Z"))

    expect_error(
        script$retrieve_line_list(fake_client(cases, max_results = 2L), ID),
        "would be incomplete"
    )
})

test_that("a retrieval by ID without cases gives an error", {
    script <- line_list_script()
    client <- fake_client(list(line_case(1, "2024-03-01T00:00:00Z")), by_id_limit = 0L)

    expect_error(script$retrieve_line_list(client, ID), "did not return 1 cases")
})

test_that("a case query is sent and an empty result keeps the columns", {
    script <- line_list_script()
    client <- fake_client(list())
    case_query <- casedb_model$CaseQuery$new(case_type_id = ID, label = "mine")

    result <- script$retrieve_line_list(client, ID, case_query = case_query)

    expect_equal(client$log$queries[[1L]]$label, "mine")
    expect_equal(nrow(result), 0L)
    expect_equal(names(result), c("case_id", "timed_at", "count", "Sex", "Region", "Lab", "Text"))
    expect_length(client$log$by_id, 0L)
})

test_that("the case query must be a CaseQuery of the case type", {
    script <- line_list_script()
    client <- fake_client(list())

    expect_error(
        script$retrieve_line_list(
            client, ID, case_query = casedb_model$CaseQuery$new(case_type_id = ID2)
        ),
        "must be equal to case_type_id"
    )
    expect_error(
        script$retrieve_line_list(
            client, ID, case_query = casedb_model$EqualsStringFilter$new(key = "a", value = "b")
        ),
        "must be a casedb_model\\$CaseQuery"
    )
    expect_length(client$log$queries, 0L)
})

test_that("the script writes the line list to an RDS file", {
    script <- line_list_script()
    output <- withr::local_tempfile(fileext = ".rds")
    withr::local_envvar(CASEDB_PORT = "8000", GEN_EPIX_ACCESS_TOKEN = "test-token")
    script$retrieve_line_list <- function(casedb_client, case_type_id) {
        data.frame(case_id = case_type_id)
    }

    expect_error(script$main("only-one"), "Usage")
    expect_output(script$main(c(ID, output)), "Retrieved 1 cases")
    expect_equal(readRDS(output), data.frame(case_id = ID))
})
