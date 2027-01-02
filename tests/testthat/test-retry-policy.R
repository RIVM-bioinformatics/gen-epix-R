test_that("authentication statuses cannot be retried", {
    expect_error(RetryPolicy$new(retryable_status_codes = c(401L, 503L), wait_schedule = 1), "401")
    policy <- RetryPolicy$new(retryable_status_codes = 503L, wait_schedule = c(1, 2))
    remote <- genepixR:::genepix_condition(
        "x", "genepix_remote_error", status_code = 503L
    )
    expect_true(policy$is_retryable(remote))
    expect_false(policy$is_retryable(genepixR:::genepix_condition("x", "genepix_service_error")))
})
