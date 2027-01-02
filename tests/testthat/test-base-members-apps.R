test_that("CaseDB rights and access", {
    access <- casedb_model$CaseTypeAccessAbac$new(
        case_type_id = A, data_collection_id = A, is_private = FALSE, add_case = TRUE,
        remove_case = FALSE, add_case_set = FALSE, remove_case_set = FALSE,
        read_col_ids = A, write_col_ids = list(), read_case_set = FALSE,
        write_case_set = FALSE
    )
    expect_true(access$has_any_rights())
    expect_true(access$is_allowed("ADD_CASE"))
    expect_true(access$is_allowed("READ_CASE", col_ids = A))
    expect_false(access$is_allowed("READ_CASE", col_ids = c(A, B)))
    expect_false(access$is_allowed("WRITE_CASE"))
    share <- casedb_model$CaseTypeShareAbac$new(
        case_type_id = A, data_collection_id = A,
        add_case_from_data_collection_ids = list(),
        remove_case_from_data_collection_ids = list(),
        add_case_set_from_data_collection_ids = list(),
        remove_case_set_from_data_collection_ids = list()
    )
    expect_false(share$has_any_rights())
    trace <- casedb_model$CaseOmopdbCohortTrace$new(
        case_id = A, cohort_id = NULL_ID, cohort_definition_id = NULL_ID
    )
    expect_true(trace$is_null())

    ref <- casedb_model$RefDataAccess$new(
        user_id = A, is_full_access = FALSE, case_type_ids = A, case_type_set_ids = list(),
        col_ids = list(), col_set_ids = list(), dim_ids = list(), ref_col_ids = list(),
        ref_dim_ids = list()
    )
    getters <- c(
        "get_case_type_filter", "get_case_type_set_filter", "get_col_filter",
        "get_col_set_filter", "get_dim_filter", "get_ref_col_filter", "get_ref_dim_filter"
    )
    filters <- lapply(getters, function(name) ref[[name]]("id"))
    expect_equal(filters[[1L]]$members, A)
    expect_equal(unname(vapply(filters, function(f) f$key, "")), rep("id", 7L))
    ref$is_full_access <- TRUE
    expect_null(ref$get_col_filter("id"))
})

test_that("case and person batches count their children", {
    cases <- casedb_model$CaseBatchForUpload$new(cases = list(
        list(read_sets = list(list(col_id = A, file_content = "x"))),
        list()
    ))
    expect_true(cases$has_read_sets && cases$has_samples() && !cases$has_seqs)
    persons <- omopdb_model$PersonBatchForUpload$new(persons = list(
        list(specimens = list(), observations = list(), measurements = list()),
        list()
    ))
    expect_false(persons$has_specimens || persons$has_observations || persons$has_measurements)
    expect_equal(persons$total_persons(), 2L)
    expect_equal(persons$total_specimens(), 0L)
    expect_equal(persons$specimen_distribution(), c("0" = 2L))
    expect_equal(persons$upload_summary()$totals$observations, 0L)
    expect_equal(persons$observation_distribution(), persons$measurement_distribution())
    expect_equal(persons$total_observations() + persons$total_measurements(), 0L)
    expect_length(omopdb_model$PersonUploadResult$new()$get_errors(), 0L)
    expect_length(casedb_model$CaseUploadResult$new()$get_errors(), 0L)
})
