test_that("each stop function raises its own genepix error class", {
    parent <- simpleError("cause")
    error <- tryCatch(stop_service_error("s", parent = parent), error = identity)
    expect_s3_class(error, c("genepix_service_error", "genepix_error", "error"), exact = FALSE)
    expect_equal(conditionMessage(error), "s")
    expect_identical(error$parent, parent)
    expect_null(conditionCall(error))
    expect_error(stop_auth_error("a"), class = "genepix_auth_error")

    remote <- tryCatch(stop_remote_error("r", 404L, detail = "d"), error = identity)
    expect_s3_class(remote, "genepix_remote_error")
    expect_equal(list(remote$status_code, remote$detail), list(404L, "d"))
})

test_that("the condition chain is searched up to the first cause", {
    inner <- tryCatch(stop_auth_error("a"), error = identity)
    middle <- tryCatch(stop_service_error("s", parent = inner), error = identity)
    outer <- simpleError("o")
    outer$parent <- middle

    expect_true(condition_chain_has(outer, "genepix_auth_error"))
    expect_true(condition_chain_has(outer, "simpleError"))
    expect_false(condition_chain_has(outer, "genepix_remote_error"))
    expect_false(condition_chain_has(NULL, "error"))
})
