# Expected hashes, IDs and sequences come from the Python models.

A <- "00000000-0000-0000-0000-000000000001"
B <- "00000000-0000-0000-0000-000000000002"

log_item <- function(code, severity) list(code = code, message = "m", severity = severity)

case_result <- function(...) {
    casedb_model$CaseUploadResult$new(...)
}

test_that("result methods keep the status and the logs", {
    result <- case_result()
    expect_true(result$is_pending())
    result$add_info("i", "info")
    result$add_warning("w", "warning")
    expect_true(result$has_infos() && result$has_warnings() && !result$has_errors())
    result$set_completed()
    expect_true(result$is_success() && result$is_completed() && result$has_log_code("i"))
    result$add_error("e", "error")
    expect_true(result$is_failed() && result$is_unsuccessful() && !result$is_mixed())
    result$add_logs(list(casedb_model$LogItem$new(code = "x", message = "m", severity = "ERROR")))
    expect_equal(vapply(result$get_errors(), function(x) x$code, ""), c("e", "x"))
    expect_length(result$get_infos(), 2L)
    expect_length(result$get_warnings(), 1L)
    result$set_mixed()
    expect_true(result$is_mixed())
    result$set_success()
    result$set_failed()
    expect_equal(result$status, "FAILED")
})

test_that("parent and batch results aggregate their nested results", {
    child <- case_result(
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

sample_batch <- function() {
    profile <- function(ids) {
        list(
            protocol_id = A, seq_profile_type = "ALLELE", format = "ORDERED_ALLELE_IDS",
            content = "", content_hash = A, allele_ids = ids
        )
    }
    sample <- function(id, ids) {
        list(
            id = id, sample = list(id = id, provider_id = A, created_in_data_collection_id = A),
            seq_profiles = list(profile(ids))
        )
    }
    seqdb_model$SampleBatchForUpload$new(
        samples = list(sample(A, list(A, NULL)), sample(B, list(B))),
        alleles = list(
            list(id = A, seq = "acgt", locus_id = A),
            list(id = B, seq = "acgta", locus_id = A)
        ),
        protocols = list(
            list(id = A, code = "used", name = "u", protocol_type = "ASSEMBLY",
                git_commit_hash = "x", git_repository_uri = "u"),
            list(id = B, code = "unused", name = "n", protocol_type = "ASSEMBLY",
                git_commit_hash = "x", git_repository_uri = "u")
        ),
        seq_categories = list(list(seq_category_set_code = "s", code = "c", name = "c"))
    )
}

test_that("sample batches refer to their reference data", {
    batch <- sample_batch()
    expect_true(batch$has_seq_profiles)
    expect_false(batch$has_seqs || batch$has_read_sets || batch$has_seq_taxonomies ||
        batch$has_seq_classifications || batch$has_pcr_measurements ||
        batch$has_ast_measurements)
    expect_equal(batch$get_n_parents(), 2L)
    expect_equal(batch$get_parents_for_upload(), batch$samples)
    expect_equal(batch$get_referenced_allele_ids(), c(A, B))
    expect_equal(batch$get_missing_allele_ids(), character())
    expect_equal(batch$get_referenced_protocol_ids(), A)
    expect_equal(batch$get_referenced_protocol_codes(), character())
    expect_equal(batch$get_referenced_seq_category_keys(), list(ids = character(), codes = character()))
    expect_equal(batch$get_unreferenced_protocols()[[1L]]$code, "unused")
    expect_length(batch$get_unreferenced_seq_categories(), 1L)
    expect_equal(
        seqdb_model$SampleBatchForUpload$get_parent_class()$class_id, "seqdb_SampleForUpload"
    )

    first <- batch$subset_by_index(1L)
    expect_equal(first$get_n_parents(), 1L)
    expect_equal(vapply(first$alleles, function(x) x$id, ""), A)
    expect_equal(first$protocols[[1L]]$code, "used")
    expect_null(first$seq_categories)
    second <- batch$subset(function(sample) sample$id == B)
    merged <- seqdb_model$SampleBatchForUpload$merge(list(first, second))
    expect_equal(merged$get_n_parents(), 2L)
    expect_false(merged$id %in% c(first$id, second$id))
    expect_equal(vapply(merged$alleles, function(x) x$id, ""), c(A, B))
    expect_error(seqdb_model$SampleBatchForUpload$merge(list()), "empty")

    batch$trim_alleles(also_exclude = B)
    batch$trim_protocols()
    batch$trim_seq_categories()
    expect_length(batch$alleles, 1L)
    expect_length(batch$protocols, 1L)
    expect_null(batch$seq_categories)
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
    expect_length(seqdb_model$SampleUploadResult$new()$get_errors(), 0L)
})

test_that("common models set the modification fields and derive names", {
    case_type <- casedb_model$CaseType$new(name = "n")
    case_type$set_created(A)
    expect_equal(case_type$modified_by, A)
    first <- case_type$created_at
    case_type$set_modified(B)
    expect_equal(case_type$modified_by, B)
    expect_equal(case_type$created_at, first)
    user <- commondb_model$User$new(key = "k", roles = "r", organization_id = A)
    expect_equal(user$get_key(), "k")
    permission <- commondb_model$Permission$new(command_name = "C", permission_type = "READ")
    expect_equal(permission$name, "C_READ")
    expect_equal(permission$sort_key, list("C", 2L))
})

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

test_that("sequences, hashes and derived IDs equal those of Python", {
    expect_equal(seqdb_model$Contig$get_seq_hash("acgt"), "48752e49-fec8-b5ae-2586-0bf7c4f4a0f0")
    profile <- seqdb_model$SeqProfile
    expect_equal(
        profile$get_allele_profile_hash(list(A, NULL)), "3269aeb6-8315-04cb-8679-ea40f7490729"
    )
    expect_equal(
        profile$get_ordered_allele_ids_representation(list(A, NULL)),
        "AAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAA="
    )
    expect_equal(
        profile$get_kmer_profile_hash(list(ac = 0.25, aa = 0.5)),
        "cfc1fdf7-7337-623c-1915-67713ff1d5c4"
    )
    expect_equal(
        profile$get_mlva_profile_hash(list(3L, NULL)), "a7a433f4-573f-250a-0d70-abad78d3f73a"
    )
    expect_equal(
        profile$get_snp_profile_hash(list(list(7L, "t"), list(2L, "g"))),
        "346e79de-2b45-072a-5f55-798a637a2810"
    )
    expect_equal(profile$get_ordered_repeat_numbers_representation(list(3L, NULL)), "[3, -1]")
    expect_equal(
        seqdb_model$SeqCategory$derive_id("set", "code"), "ad2e0b17-cb63-59da-9159-f45249c63b6c"
    )
    expect_equal(
        seqdb_model$Protocol$derive_id(
            "abc", "SEQ_DISTANCE", seq_distance_type = "SNP_HAMMING", ref_seq_id = A
        ),
        "dcbcde49-4b60-5e2f-bb15-a0e0813d3d3b"
    )
    expect_error(seqdb_model$Protocol$derive_id("abc", "SEQ_PROFILE"), "seq_profile_type")

    contig <- seqdb_model$Contig$new(seq = "H4sIAAAAAAAC/0tMTi/JAwAF3CLnBQAAAA==",
        seq_format = "STR_DNA_GZB64")
    expect_equal(contig$get_nucleotide_seq(), "acgtn")
    expect_null(contig$get_ref_seq_id())
    ref_based <- seqdb_model$Contig$new(seq = "x", seq_format = "JDNA_REF_BASED_B64")
    expect_error(ref_based$get_ref_seq_id(), "not supported in R")
    expect_error(ref_based$get_nucleotide_seq("acgt"), "not supported in R")
    expect_equal(
        seqdb_model$Seq$get_nucleotide_seq_from_nextclade_format("acgtacgtac", list(
            substitutions = "A1G", non_acgtns = "R:3-4", missings = "5", deletions = "6-7",
            insertions = "8:AC", alignment_start = 1L, alignment_end = 9L
        )),
        "gcrrntaca"
    )
})

test_that("sequence computed fields and QC sorting", {
    seq <- seqdb_model$Seq$new(
        sample_id = A, protocol_id = A,
        contigs = list(list(seq = "a", length = 10L), list(seq = "c", length = 4L))
    )
    expect_true(seq$is_available)
    expect_equal(
        c(seq$n_contigs, seq$length, seq$max_contig_length, seq$min_contig_length,
            seq$median_contig_length, seq$n50),
        c(2, 14, 10, 4, 7, 10)
    )
    expect_equal(seq$get_ref_seq_ids(), character())
    seq$qc_result_machine <- "PASS"
    expect_equal(seq$qc_result, "PASS")
    seq$qc_result_human <- "WARN"
    seq$qc_score <- 2
    expect_equal(seqdb_model$Seq$get_sort_key(seq), c(3, 2))
    read_set <- seqdb_model$ReadSet$new(protocol_id = A, sample_id = A)
    expect_false(read_set$is_available)
    locus_set <- seqdb_model$LocusSet$new(name = "n", code = "c", locus_ids = c(A, B))
    expect_equal(locus_set$n_loci, 2L)
    distance <- seqdb_model$SeqDistance$new(
        sample_id = A, seq_profile_id = A, protocol_id = A, content = sprintf('{"%s": 2}', B),
        format = "PROFILE_DISTANCE_MAP"
    )
    expect_equal(distance$get_profile_distance_map(), stats::setNames(2, B))
})

test_that("sequence profiles decode their content", {
    profile <- function(type, format, content) {
        seqdb_model$SeqProfile$new(
            protocol_id = A, sample_id = A, seq_profile_type = type, format = format,
            content = content, content_hash = A
        )
    }
    allele <- profile(
        "ALLELE", "ORDERED_ALLELE_IDS",
        "AAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAA="
    )
    expect_equal(allele$get_allele_ids(), c(A, NA))
    expect_null(allele$get_allele_id_bytes()[[2L]])
    expect_equal(dim(allele$get_allele_array()), c(2L, 16L))
    expect_equal(allele$get_n_loci(), 1L)
    nextclade <- profile("SNP", "NEXTCLADE", paste0(
        '{"substitutions": "A5G,C2T", "non_acgtns": "R:7-8", "missings": "9",',
        ' "alignment_start": 3, "alignment_end": 18}'
    ))
    expect_equal(nextclade$get_snps()$position, c(2L, 5L, 7L, 8L))
    expect_equal(
        nextclade$get_missing_seq_ranges(20L),
        data.frame(start = c(1L, 9L, 19L), end = c(2L, 9L, 20L))
    )
    expect_equal(nextclade$get_aligned_nucleotide_seq(), nextclade$content)
    expect_equal(
        profile("MLVA", "ORDERED_REPEAT_NUMBERS", "[3, -1]")$get_repeat_numbers(), c(3L, -1L)
    )
    expect_equal(
        profile("KMER", "KMER_FREQUENCY_MAP", '{"ac": 0.5}')$get_kmer_frequency_map(),
        c(ac = 0.5)
    )
})

test_that("protocols and categories for upload convert to models", {
    upload <- seqdb_model$ProtocolForUpload$new(
        code = "p", name = "p", protocol_type = "SEQ_DISTANCE",
        seq_distance_type = "SNP_HAMMING", ref_seq_id = A, git_commit_hash = "abc"
    )
    expect_equal(upload$get_derived_id(), "dcbcde49-4b60-5e2f-bb15-a0e0813d3d3b")
    protocol <- upload$to_protocol()
    expect_equal(protocol$class_id(), "seqdb_Protocol")
    expect_equal(protocol$get_seq_profile_type_for_distance_protocol(), "SNP")
    expect_equal(seqdb_model$Protocol$get_set_field("SEQ_PROFILE", "SNP"), "ref_seq_id")
    category <- seqdb_model$SeqCategoryForUpload$new(
        seq_category_set_id = A, seq_category_set_code = "set", code = "code", name = "n"
    )$to_seq_category()
    expect_equal(category$id, "ad2e0b17-cb63-59da-9159-f45249c63b6c")
    expect_null(category$seq_category_set)
})

test_that("filters match values, columns and rows", {
    filter <- common_EqualsStringFilter$new(key = "a", value = "x")
    expect_true(filter$match_value("x"))
    expect_false(filter$match_value(NULL))
    expect_equal(filter$match_column(c("x", NA, "y")), c(TRUE, FALSE, FALSE))
    expect_equal(filter$filter_column(c("x", "y", "x")), c("x", "x"))
    rows <- list(list(a = "x"), list(a = "y"), list(b = "x"))
    expect_equal(filter$match_rows(rows), c(TRUE, FALSE, FALSE))
    expect_equal(filter$filter_rows(rows), rows[1L])
    expect_true(filter$match_row(list(a = "X"), map_fn = tolower))
    expect_false(filter$is_composite)
    expect_equal(filter$set_key(toupper)$get_key(), "A")

    exists <- common_ExistsFilter$new(key = "a")
    expect_equal(exists$match_column(c(1, NA)), c(TRUE, FALSE))
    expect_equal(exists$match_rows(list(list(a = 1), list())), c(TRUE, FALSE))
    none <- common_NoFilter$new(invert = TRUE)
    expect_false(none$match_value(1) || none$match_row(list()))
    expect_equal(none$filter_column(1:3), integer())
    expect_equal(none$filter_rows(list(list())), list())
    expect_equal(none$match_rows(list(1, 2)), c(FALSE, FALSE))

    composite <- common_CompositeFilter$new(
        operator = "AND",
        filters = list(
            common_NumberRangeFilter$new(key = "n", lower_bound = 1, upper_bound = 3),
            common_CompositeFilter$new(operator = "NOT", filters = list(
                common_EqualsStringFilter$new(key = "a", value = "x")
            ))
        )
    )
    rows <- list(list(n = 2, a = "y"), list(n = 2, a = "x"), list(n = 3, a = "y"))
    expect_true(composite$is_composite)
    expect_equal(composite$match_rows(rows), c(TRUE, FALSE, FALSE))
    expect_equal(composite$filter_rows(rows), rows[1L])
    expect_true(composite$match_row(rows[[1L]], map_fn = list(n = function(x) x)))
    expect_equal(composite$get_depth(), 2L)
    expect_equal(composite$get_keys(), c("n", "a"))
    composite$set_keys(list(n = "m"))
    expect_equal(composite$get_keys(), c("m", "a"))

    partial <- common_PartialDateRangeFilter$new(
        key = "d", lower_bound = "2024-Q2", upper_bound = "2024-W30"
    )
    expect_equal(partial$match_column(c("2024-05", "2024-03-31", "2024-08")), c(TRUE, FALSE, FALSE))
    expect_equal(
        format(common_PartialDateRangeFilter$fromisoformat("2024-01-02"), "%d", tz = "UTC"), "02"
    )
})
