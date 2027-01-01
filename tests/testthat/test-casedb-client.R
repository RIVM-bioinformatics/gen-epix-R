CASE_TYPE <- "00000000-0000-4000-8000-00000000000a"
CASE <- "00000000-0000-4000-8000-00000000000b"
COL <- "00000000-0000-4000-8000-00000000000c"

casedb_client <- function(...) {
    CasedbClient$new(host = "api.example", auth = TokenProviderAuth$new(function() "t-1"), ...)
}

body_json <- function(req) {
    as.character(jsonlite::toJSON(httr2::req_get_body(req), auto_unbox = TRUE, null = "null"))
}

test_that("the tree request names the tree algorithm as the API does", {
    log <- local_requests(function(req, i) {
        json_response(list(tree_algorithm_code = "SLINK", newick_repr = "();"))
    })
    casedb_client()$retrieve_phylogenetic_tree_by_cases(
        casedb_command$RetrievePhylogeneticTreeByCasesCommand$new(
            case_type_id = CASE_TYPE, tree_algorithm = "SLINK",
            genetic_distance_col_id = COL, case_ids = CASE
        )
    )
    expect_equal(log$requests[[1L]]$url, "https://api.example/v1/calculate/phylogenetic_tree")
    expect_match(body_json(log$requests[[1L]]), '"tree_algorithm_code":"SLINK"', fixed = TRUE)
})

test_that("the FASTA request sends the token in the form and streams the text", {
    log <- local_requests(function(req, i) {
        httr2::response(
            status_code = 200L,
            body = httr2:::StreamingBody$new(rawConnection(charToRaw(">a\nACGT\n")))
        )
    })
    chunks <- character()
    casedb_client()$retrieve_genetic_sequence_fasta_by_case(
        casedb_command$RetrieveGeneticSequenceFastaByCaseCommand$new(
            case_type_id = CASE_TYPE, genetic_sequence_col_id = COL, case_ids = list(CASE, COL)
        ),
        on_chunk = function(chunk) chunks <<- c(chunks, chunk)
    )
    req <- log$requests[[1L]]
    expect_null(request_header(req, "Authorization"))
    form <- req$body$data
    expect_equal(unclass(form$token), "t-1")
    expect_equal(sum(names(form) == "case_ids"), 2L)
    expect_equal(paste(chunks, collapse = ""), ">a\nACGT\n")
})

test_that("file content is sent as base64, also for binary data", {
    log <- local_requests(function(req, i) json_response(CASE))
    content <- as.raw(c(0x1f, 0x8b, 0x00, 0xff))
    id <- casedb_client()$create_file_for_seq(casedb_command$CreateFileForSeqCommand$new(
        case_id = CASE, col_id = COL, file_content = content, file_compression = "GZIP"
    ))
    req <- log$requests[[1L]]
    expect_equal(id, CASE)
    expect_equal(req$url, paste0("https://api.example/v1/create_file_for_seq/", CASE, "/", COL))
    expect_equal(
        jsonlite::base64_dec(httr2::req_get_body(req)$file_content), content
    )
})

test_that("CaseDB methods decode their results", {
    log <- local_requests(function(req, i) {
        switch(i,
            json_response(structure(list(TRUE), names = CASE)),
            json_response(list()),
            json_response(list(list(id = CASE, distances = structure(list(), names = character()))))
        )
    })
    client <- casedb_client()

    own <- client$retrieve_is_own_cases(
        casedb_command$RetrieveIsOwnCasesCommand$new(case_type_id = CASE_TYPE, case_ids = CASE)
    )
    client$retrieve_protocols(
        casedb_command$RetrieveProtocolsCommand$new(protocol_type = "ASSEMBLY")
    )
    distances <- client$retrieve_seq_distances_by_cases(
        casedb_command$RetrieveSeqDistancesByCasesCommand$new(
            case_type_id = CASE_TYPE, case_ids = CASE, genetic_distance_col_id = COL,
            filter_other_cases = FALSE
        )
    )

    expect_equal(own, structure(TRUE, names = CASE))
    expect_equal(log$requests[[2L]]$url, "https://api.example/v1/retrieve/assembly_protocols")
    expect_match(body_json(log$requests[[3L]]), '"filter_other_cases":false', fixed = TRUE)
    expect_equal(distances[[1L]]$class_id(), "casedb_CaseSeqDistance")
})

test_that("CaseDB clients have the commondb methods and the casedb routes", {
    local_requests(function(req, i) json_response(list()))
    client <- casedb_client()
    expect_equal(
        client$crud(casedb_command$CaseSetCrudCommand$new(operation = "READ_ALL")), list()
    )
    expect_equal(
        client$retrieve_outages(casedb_command$RetrieveOutagesCommand$new()), list()
    )
})
