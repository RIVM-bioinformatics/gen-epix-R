ID <- "00000000-0000-4000-8000-000000000001"

test_that("fields are checked when an object is created", {
    expect_error(casedb_model$Case$new(), "is required")
    expect_error(casedb_model$CaseQuery$new(case_type_id = "not-a-uuid"), "a UUID is expected")
    expect_error(casedb_model$CaseQuery$new(case_type_id = ID, other = 1), "no field other")
    expect_error(casedb_model$CaseQuery$new(case_type_id = NULL), "not NULL")
    query <- casedb_model$CaseQuery$new(case_type_id = ID)
    expect_null(query$filter)
    # Later changes are not checked, as in pydantic.
    query$label <- 1
    expect_equal(query$label, 1)
})

test_that("values become R types and go back to the API form", {
    case <- casedb_model$Case$new(
        case_type_id = ID,
        created_in_data_collection_id = ID,
        timed_at = "2026-01-02T03:04:05.123456+01:00",
        content = stats::setNames(list("x", NULL), c(ID, "b"))
    )
    expect_s3_class(case$timed_at, "POSIXct")
    expect_equal(case$content, stats::setNames(c("x", NA), c(ID, "b")))
    wire <- as.character(jsonlite::toJSON(case$to_wire(), auto_unbox = TRUE, null = "null"))
    expect_match(wire, '"timed_at":"2026-01-02T02:04:05.123456Z"', fixed = TRUE)
    expect_match(wire, '"b":null', fixed = TRUE)
})

test_that("sets stay arrays, and integer enumerations use their names", {
    user <- casedb_model$User$new(
        key = "a@b.c", roles = "ORG_USER", organization_id = ID
    )
    expect_match(
        as.character(jsonlite::toJSON(user$to_wire(), auto_unbox = TRUE, null = "null")),
        '"roles":["ORG_USER"]', fixed = TRUE
    )
    type <- casedb_model$GeneticDistanceProtocol$new(
        seqdb_seq_distance_protocol_id = ID, name = "n", seqdb_seq_distance_type = 1L,
        seqdb_is_integer_distance = TRUE, min_scale_unit = 1
    )
    expect_type(type$seqdb_seq_distance_type, "character")
    expect_equal(type$to_wire()$seqdb_seq_distance_type, 1L)
})

test_that("JSON objects are decoded and unknown fields are ignored", {
    result <- genepixR:::decode_object(casedb_CaseQueryResult, list(
        case_query = list(
            case_type_id = ID,
            filter = list(
                type = "COMPOSITE", operator = "AND",
                filters = list(list(type = "EQUALS_UUID", key = "id", value = ID))
            )
        ),
        case_ids = list(ID),
        is_max_results_exceeded = FALSE,
        added_by_a_newer_server = 1
    ))
    expect_equal(result$case_ids, ID)
    expect_equal(result$case_query$filter$filters[[1L]]$class_id(), "common_EqualsUuidFilter")
})

test_that("fields that pydantic writes as JSON text are written and read as text", {
    concept <- casedb_model$Concept$new(
        concept_set_id = ID, code = "c", props = '{"a": 1}'
    )
    expect_equal(concept$props, list(a = 1L))
    expect_equal(concept$to_wire()$props, '{"a":1}')
})

test_that("equals compares fields and deep clones copy nested objects", {
    query <- casedb_model$CaseQuery$new(
        case_type_id = ID,
        datetime_range_filter = casedb_model$DatetimeRangeFilter$new(
            lower_bound = "2026-01-01T00:00:00Z"
        )
    )
    copy <- query$clone(deep = TRUE)
    expect_true(query$equals(copy))
    copy$datetime_range_filter$lower_bound <- NULL
    expect_false(query$equals(copy))
    expect_false(is.null(query$datetime_range_filter$lower_bound))
})

test_that("CRUD commands name their model class", {
    command <- casedb_command$CaseSetCrudCommand$new(operation = "READ_ALL")
    expect_equal(command$MODEL_CLASS$classname, "CaseSet")
    expect_error(casedb_command$CaseSetCrudCommand$new(operation = "DROP"), "one of")
})
