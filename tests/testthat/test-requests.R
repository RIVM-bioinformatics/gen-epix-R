test_that("path segments encode reserved and non-ASCII characters", {
    expect_equal(path_segment("a b/c?d#e"), "a%20b%2Fc%3Fd%23e")
    expect_equal(path_segment("\u00e9"), "%C3%A9")
    expect_equal(path_segment(1L), "1")
})

test_that("lists of objects are decoded with the model", {
    expect_equal(decode_many(commondb_model$Organization, list()), list())
    decoded <- decode_many(
        commondb_model$Organization,
        list(list(id = ID, code = "a", name = "a"), list(id = ID2, code = "b", name = "b"))
    )
    expect_equal(vapply(decoded, function(x) x$id, ""), c(ID, ID2))
})

test_that("JSON maps become named vectors, also when they are empty", {
    expect_equal(named_logical(list(a = TRUE, b = FALSE)), c(a = TRUE, b = FALSE))
    expect_equal(named_logical(list()), structure(logical(), names = character()))
    expect_equal(named_values(list(a = "x")), c(a = "x"))
    expect_equal(named_values(NULL), structure(character(), names = character()))
})

test_that("only fields at their default can be left out of a request", {
    command <- function(...) {
        commondb_command$OrganizationCrudCommand$new(operation = "READ_ALL", ...)
    }
    # id, created_at and an empty props are never reported.
    expect_equal(unsent_fields(command(), "operation"), character())
    expect_equal(
        unsent_fields(command(verify_same_service_links = TRUE, limit = 0), "operation"),
        character()
    )
    expect_equal(
        unsent_fields(
            command(verify_same_service_links = FALSE, limit = 1L, props = list(a = 1)),
            "operation"
        ),
        c("props", "limit", "verify_same_service_links")
    )
    expect_equal(unsent_fields(command(), character()), "operation")
})

test_that("a request gets the sent fields of the expected command in wire form", {
    cmd <- commondb_command$UpdateUserCommand$new(tgt_user_id = ID, is_active = FALSE)

    fields <- request_fields(cmd, "UpdateUserCommand", c("tgt_user_id", "is_active", "roles"))
    expect_equal(fields$tgt_user_id, ID)
    expect_false(fields$is_active)
    expect_false("organization_id" %in% names(fields))
    expect_equal(
        names(request_fields(cmd, "UpdateUserCommand", "tgt_user_id", raw = "is_active")),
        "tgt_user_id"
    )
    expect_error(
        request_fields(cmd, "UpdateUserCommand", "tgt_user_id"),
        "does not receive is_active"
    )
    expect_error(request_fields(cmd, "AnonymizeUserCommand"), "must be a AnonymizeUserCommand")
    expect_error(request_fields(list(), "UpdateUserCommand"), "must be a UpdateUserCommand")
})
