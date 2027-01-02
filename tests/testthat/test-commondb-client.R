test_that("commondb methods send the fields of the Python request bodies", {
    user <- list(id = ID, roles = list("r"), organization_id = ID2)
    log <- local_requests(function(req, i) {
        switch(i,
            json_response(list(
                key = "k", roles = list("r"), invited_by_user_id = ID,
                organization_id = ID2, token = "t", expires_at = "2030-01-01T00:00:00Z"
            )),
            json_response(user),
            json_response(user),
            json_response(list(list(data_collection_set_id = ID, data_collection_id = ID2))),
            json_response(list(feature_flags = list(a = TRUE, b = FALSE)))
        )
    })
    client <- commondb_client()

    client$invite_user(commondb_command$InviteUserCommand$new(
        key = "k", roles = "r", organization_id = ID2
    ))
    client$register_invited_user(commondb_command$RegisterInvitedUserCommand$new(token = "a/b"))
    client$update_user(commondb_command$UpdateUserCommand$new(tgt_user_id = ID, is_active = FALSE))
    members <- client$data_collection_set_data_collection_update_association(
        commondb_command$DataCollectionSetDataCollectionUpdateAssociationCommand$new(
            obj_id1 = ID,
            association_objs = list(list(data_collection_set_id = ID, data_collection_id = ID2))
        )
    )
    flags <- client$retrieve_feature_flags(commondb_command$RetrieveFeatureFlagsCommand$new())

    expect_equal(
        body_json(log$requests[[1L]]),
        sprintf('{"key":"k","description":null,"roles":["r"],"organization_id":"%s"}', ID2)
    )
    expect_equal(log$requests[[2L]]$url, "https://api.example/v1/user_registrations/a%2Fb")
    expect_equal(log$requests[[3L]]$url, paste0("https://api.example/v1/update_user/", ID))
    expect_equal(
        body_json(log$requests[[3L]]),
        '{"is_active":false,"roles":null,"organization_id":null}'
    )
    expect_equal(
        log$requests[[4L]]$url,
        paste0("https://api.example/v1/data_collection_sets/", ID, "/data_collections")
    )
    expect_match(body_json(log$requests[[4L]]), '^\\{"data_collection_set_members":\\[\\{')
    expect_equal(members[[1L]]$data_collection_id, ID2)
    expect_equal(flags, c(a = TRUE, b = FALSE))
})

test_that("a command field that the API does not receive gives an error", {
    log <- local_requests(function(req, i) json_response())
    command <- commondb_command$InviteUserCommand$new(
        key = "k", email = "a@b.nl", roles = "r", organization_id = ID
    )
    expect_error(commondb_client()$invite_user(command), "does not receive email")
    expect_error(
        commondb_client()$retrieve_own_user(commondb_command$RetrieveOutagesCommand$new()),
        "RetrieveOwnUserCommand"
    )
    expect_length(log$requests, 0L)
})
