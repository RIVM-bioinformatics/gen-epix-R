organization_command <- function(operation, ...) {
    commondb_command$OrganizationCrudCommand$new(operation = operation, ...)
}

organization <- function(id = ID) list(id = id, code = "c", name = "n")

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
    expect_match(body_json(log$requests[[2L]]), '"value":"n"', fixed = TRUE)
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
    expect_match(body_json(log$requests[[1L]]), '^\\[\\{.*"code":"c"')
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
