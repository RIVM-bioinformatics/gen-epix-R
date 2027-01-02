test_that("create_file sends the file content as base64", {
    log <- local_requests(function(req, i) json_response(ID))
    content <- as.raw(c(0x1f, 0x8b, 0x00))
    client <- SeqdbClient$new(host = "api.example")

    result <- client$create_file(seqdb_command$CreateFileCommand$new(
        file = list(content = content), format = "FASTA", compression = "GZIP"
    ))

    body <- httr2::req_get_body(log$requests[[1L]])
    expect_equal(result, ID)
    expect_equal(jsonlite::base64_dec(body$content), content)
    expect_equal(body$format, 2L)
    expect_equal(body$compression, 2L)
})

test_that("SeqDB methods handle maps, empty results and dates", {
    local_requests(function(req, i) {
        switch(i,
            httr2::response(status_code = 200L),
            json_response(structure(list(ID2), names = ID)),
            json_response("2030-01-01T12:00:00+00:00"),
            json_response(NULL)
        )
    })
    client <- SeqdbClient$new(host = "api.example")

    tree <- client$calculate_phylogenetic_tree(
        seqdb_command$CalculatePhylogeneticTreeCommand$new(
            protocol_id = ID, tree_algorithm = "SLINK", seq_profile_ids = list(ID)
        )
    )
    best <- client$retrieve_best_seq_per_sample(
        seqdb_command$RetrieveBestSeqPerSampleCommand$new(sample_ids = list(ID))
    )
    command <- seqdb_command$RetrieveSeqDistanceLastModifiedCommand$new(protocol_id = ID)
    modified <- client$retrieve_seq_distance_last_modified(command)
    never <- client$retrieve_seq_distance_last_modified(command)

    expect_null(tree)
    expect_equal(best, structure(ID2, names = ID))
    expect_equal(format(modified, "%Y-%m-%d %H", tz = "UTC"), "2030-01-01 12")
    expect_null(never)
})

test_that("only sequence distance protocols are returned", {
    protocol <- function(id, type) {
        list(id = id, protocol_type = type, code = "c", name = "n")
    }
    log <- local_requests(function(req, i) {
        json_response(list(protocol(ID, "SEQ_DISTANCE"), protocol(ID2, "ASSEMBLY")))
    })
    ids <- SeqdbClient$new(host = "api.example")$retrieve_seq_distance_protocol_ids()
    expect_equal(ids, ID)
    expect_equal(log$requests[[1L]]$url, "https://api.example/v1/protocols")
})
