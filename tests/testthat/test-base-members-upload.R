log_item <- function(code, severity) list(code = code, message = "m", severity = severity)

test_that("parent and batch results aggregate their nested results", {
    child <- casedb_model$CaseUploadResult$new(
        status = "CREATED",
        seqs = list(list(status = "FAILED", logs = list(log_item("s", "ERROR")))),
        identifiers = list(list(status = "CREATED")),
        data_issues = list(
            list(col_id = A, data_issue_type = "INVALID", code = "b",
                original_value = NULL, updated_value = NULL, message = NULL),
            list(col_id = A, data_issue_type = "CONFLICT", code = "a",
                original_value = NULL, updated_value = NULL, message = NULL)
        )
    )
    batch <- casedb_model$CaseBatchUploadResult$new(cases = list(child))
    expect_equal(batch$get_parent_results(), list(child))
    expect_equal(batch$get_status_count()[["FAILED"]], 1L)
    expect_equal(child$get_child_results_field_names, NULL)
    expect_equal(
        casedb_model$CaseUploadResult$get_child_results_field_names(), c("read_sets", "seqs")
    )
    expect_length(child$get_identifier_upload_results(), 1L)
    expect_null(child$seqs[[1L]]$get_identifier_upload_results())
    expect_length(child$get_errors(), 1L)
    expect_length(child$get_error_data_issues(), 2L)

    child$convert_status("CREATED", "UPDATED")
    expect_equal(child$identifiers[[1L]]$status, "UPDATED")
    child$propagate_child_failures()
    expect_true(child$has_log_code("6a1f3d0c"))
    child$identifiers[[1L]]$status <- "FAILED"
    child$propagate_identifier_failures()
    expect_false(child$has_log_code("d8f21b6a"))
    child$identifiers[[1L]]$status <- "CREATED"
    child$mark_rolled_back()
    expect_equal(child$identifiers[[1L]]$status, "FAILED")
    child$update_status_with_data_issues()
    expect_true(any(vapply(
        child$logs, function(x) x$message == "Data has errors: a, b", logical(1)
    )))
    batch$resolve_status()
    expect_equal(batch$status, "FAILED")
    expect_equal(casedb_model$CaseBatchUploadResult$new(cases = list())$get_status_count(
        include_self = FALSE
    )[["PENDING"]], 0L)
})

test_that("batches select and merge their parents", {
    batch <- sample_batch()
    expect_equal(batch$get_n_parents(), 2L)
    expect_equal(batch$get_parents_for_upload(), batch$samples)
    expect_equal(
        seqdb_model$SampleBatchForUpload$get_parent_class()$class_id, "seqdb_SampleForUpload"
    )

    first <- batch$subset_by_index(1L)
    expect_equal(first$get_n_parents(), 1L)
    expect_equal(vapply(first$alleles, function(x) x$id, ""), A)
    expect_equal(first$protocols[[1L]]$code, "used")
    expect_null(first$seq_categories)
    expect_equal(batch$subset_by_index(-1L)$get_parents_for_upload()[[1L]]$id, B)
    second <- batch$subset(function(sample) sample$id == B)
    merged <- seqdb_model$SampleBatchForUpload$merge(list(first, second))
    expect_equal(merged$get_n_parents(), 2L)
    expect_false(merged$id %in% c(first$id, second$id))
    expect_equal(vapply(merged$alleles, function(x) x$id, ""), c(A, B))
    expect_error(seqdb_model$SampleBatchForUpload$merge(list()), "empty")
})

test_that("subset_by_index rejects indices outside the batch", {
    batch <- sample_batch()
    for (indices in list(3L, -3L, 0L, c(1L, 5L), NA_integer_, 1.5, "1", TRUE)) {
        expect_error(batch$subset_by_index(indices), "from 1 to 2", info = deparse(indices))
    }
    expect_equal(batch$subset_by_index(integer())$get_n_parents(), 0L)
})

test_that("parents rename a child and its references", {
    parent <- seqdb_model$SampleForUpload$new(
        identifiers = list(list(identifier_issuer_code = "c", external_id = "e")),
        sample = list(id = A, provider_id = A, created_in_data_collection_id = A),
        read_sets = list(list(id = A, protocol_id = A, fwd_uri = "u")),
        seqs = list(list(id = B, protocol_id = A, read_set_id = A, sample_id = A))
    )
    expect_equal(parent$get_identifiers()[[1L]]$external_id, "e")
    expect_equal(parent$get_parent()$id, A)
    expect_equal(
        vapply(seqdb_model$SampleForUpload$get_child_order(), function(x) x$classname, "")[[1L]],
        "ReadSet"
    )
    parent$replace_child_id(parent$read_sets[[1L]], B)
    expect_equal(parent$read_sets[[1L]]$id, B)
    expect_equal(parent$seqs[[1L]]$read_set_id, B)

    batch <- seqdb_model$SampleBatchForUpload$new(samples = list(parent))
    expect_equal(
        batch$get_all_children_for_upload(seqdb_model$ReadSet)[[1L]]$id, B
    )
})
