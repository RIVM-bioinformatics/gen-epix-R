ID <- "00000000-0000-4000-8000-000000000001"
ID2 <- "00000000-0000-4000-8000-000000000002"

commondb_client <- function(...) CommondbClient$new(host = "api.example", ...)

organization_command <- function(operation, ...) {
    commondb_command$OrganizationCrudCommand$new(operation = operation, ...)
}

organization <- function(id = ID) list(id = id, code = "c", name = "n")

sent_body <- function(req) {
    as.character(jsonlite::toJSON(httr2::req_get_body(req), auto_unbox = TRUE, null = "null"))
}

test_that("every catalog route has a command class and an ID field", {
    for (app in names(CRUD_ROUTES)) {
        for (name in names(CRUD_ROUTES[[app]])) {
            route <- CRUD_ROUTES[[app]][[name]]
            command <- class_by_name(name)$new(operation = "READ_ONE", obj_ids = "x")
            request <- build_crud_request(command, route)
            expect_equal(request$path, paste0(route[["path"]], "/x"))
            expect_true(
                route[["id_field"]] %in% names(command$MODEL_CLASS$field_specs),
                info = name
            )
        }
    }
})

test_that("read operations use the routes of the catalog", {
    log <- local_requests(function(req, i) {
        switch(i,
            json_response(list(organization(), organization(ID2))),
            json_response(list(ID)),
            json_response(organization()),
            json_response(list(organization()))
        )
    })
    client <- commondb_client()

    all <- client$crud(organization_command("READ_ALL", limit = 100000L))
    ids <- client$crud(organization_command(
        "READ_ALL",
        query_filter = list(type = "EQUALS_STRING", key = "name", value = "n"),
        return_id = TRUE
    ))
    one <- client$crud(organization_command("READ_ONE", obj_ids = ID))
    some <- client$crud(organization_command("READ_SOME", obj_ids = c(ID, ID2)))

    expect_equal(log$requests[[1L]]$url, "https://api.example/v1/organizations?limit=100000")
    expect_equal(all[[2L]]$id, ID2)
    expect_equal(log$requests[[2L]]$method, "POST")
    expect_equal(log$requests[[2L]]$url, "https://api.example/v1/organizations/query/ids")
    expect_match(sent_body(log$requests[[2L]]), '"value":"n"', fixed = TRUE)
    expect_equal(ids, ID)
    expect_equal(one$class_id(), "commondb_Organization")
    expect_equal(log$requests[[3L]]$url, paste0("https://api.example/v1/organizations/", ID))
    expect_equal(
        utils::URLdecode(log$requests[[4L]]$url),
        sprintf('https://api.example/v1/organizations/batch?ids=["%s","%s"]', ID, ID2)
    )
    expect_length(some, 1L)
})

test_that("write and delete operations send objects and IDs", {
    log <- local_requests(function(req, i) {
        switch(i,
            json_response(list(organization())),
            json_response(organization()),
            json_response(list(ID, ID2)),
            httr2::response(status_code = 200L)
        )
    })
    client <- commondb_client()

    client$crud(organization_command("CREATE_SOME", objs = list(list(code = "c", name = "n"))))
    client$crud(organization_command(
        "UPDATE_ONE",
        objs = commondb_model$Organization$new(id = ID, code = "c", name = "n")
    ))
    deleted <- client$crud(organization_command("DELETE_SOME", obj_ids = list(ID, ID2)))
    nothing <- client$crud(organization_command("DELETE_ALL"))

    expect_equal(log$requests[[1L]]$url, "https://api.example/v1/organizations/batch")
    expect_match(sent_body(log$requests[[1L]]), '^\\[\\{.*"code":"c"')
    expect_equal(log$requests[[2L]]$method, "PUT")
    expect_equal(log$requests[[2L]]$url, paste0("https://api.example/v1/organizations/", ID))
    expect_equal(log$requests[[3L]]$method, "DELETE")
    expect_equal(deleted, c(ID, ID2))
    expect_equal(log$requests[[4L]]$url, "https://api.example/v1/organizations")
    expect_null(nothing)
})

test_that("UPDATE_ONE uses the ID field of the entity", {
    command <- omopdb_command$ConceptCrudCommand$new(
        operation = "UPDATE_ONE",
        objs = do.call(
            omopdb_model$Concept$new,
            list(
                concept_id = ID, concept_name = "n", domain_id = ID, vocabulary_id = ID,
                concept_class_id = ID, concept_code = "c",
                valid_start_date = "2000-01-01", valid_end_date = "2099-12-31"
            )
        )
    )
    request <- build_crud_request(command, CRUD_ROUTES$omopdb$omopdb_ConceptCrudCommand)
    expect_equal(request$path, paste0("/Concepts/", ID))
})

test_that("invalid CRUD commands give an error before any request", {
    log <- local_requests(function(req, i) json_response())
    client <- commondb_client()
    filter <- list(type = "EQUALS_STRING", key = "name", value = "n")

    expect_error(client$crud(organization_command("DELETE_ALL", obj_ids = ID)), "obj_ids")
    expect_error(client$crud(organization_command("DELETE_ALL", limit = 1L)), "limit")
    expect_error(
        client$crud(organization_command("DELETE_ALL", query_filter = filter)), "query_filter"
    )
    expect_error(client$crud(organization_command("READ_ONE")), "one ID")
    expect_error(client$crud(organization_command("READ_ONE", obj_ids = c(ID, ID2))), "one ID")
    expect_error(client$crud(organization_command("READ_SOME", obj_ids = list())), "one or more")
    expect_error(client$crud(organization_command("EXISTS_ONE", obj_ids = ID)), "not expose")
    expect_error(client$crud(organization_command("READ_ALL", return_id = TRUE)), "return_id")
    expect_error(
        client$crud(organization_command("READ_ALL", access_filter = filter)), "access_filter"
    )
    expect_error(
        client$crud(organization_command(
            "CREATE_ONE",
            objs = list(code = "c", name = "n"), verify_other_service_links = TRUE
        )),
        "verify_other_service_links"
    )
    expect_error(
        client$crud(organization_command("CREATE_ONE", objs = list(code = "c", nmae = "n"))),
        "no field nmae"
    )
    expect_error(
        client$crud(organization_command(
            "CREATE_ONE",
            objs = commondb_model$Outage$new()
        )),
        "Organization"
    )
    expect_error(
        client$crud(casedb_command$CaseSetCrudCommand$new(operation = "READ_ALL")),
        "no route"
    )
    expect_length(log$requests, 0L)
})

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
        sent_body(log$requests[[1L]]),
        sprintf('{"key":"k","description":null,"roles":["r"],"organization_id":"%s"}', ID2)
    )
    expect_equal(log$requests[[2L]]$url, "https://api.example/v1/user_registrations/a%2Fb")
    expect_equal(log$requests[[3L]]$url, paste0("https://api.example/v1/update_user/", ID))
    expect_equal(
        sent_body(log$requests[[3L]]),
        '{"is_active":false,"roles":null,"organization_id":null}'
    )
    expect_equal(
        log$requests[[4L]]$url,
        paste0("https://api.example/v1/data_collection_sets/", ID, "/data_collections")
    )
    expect_match(sent_body(log$requests[[4L]]), '^\\{"data_collection_set_members":\\[\\{')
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

test_that("create_client uses the settings, the token and the retry policy", {
    log <- local_requests(function(req, i) json_response(list()))
    settings <- ClientSettings$new(host = "api.example", port = 8443)
    policy <- RetryPolicy$new(retryable_status_codes = 503L, wait_schedule = 0)

    client <- create_client("commondb", token = "t-1", retry_policy = policy, settings = settings)
    client$retrieve_outages(commondb_command$RetrieveOutagesCommand$new())

    expect_s3_class(client, "CommondbClient")
    expect_identical(client$retry_policy, policy)
    expect_equal(log$requests[[1L]]$url, "https://api.example:8443/v1/retrieve/outages")
    expect_equal(request_header(log$requests[[1L]], "Authorization"), "Bearer t-1")
    expect_equal(client$get_access_token(), "t-1")
    expect_error(
        create_client("commondb", token = "t", token_provider = function() "t", settings = settings),
        "not both"
    )
})
