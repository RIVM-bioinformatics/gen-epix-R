test_that("OMOPDB traces go to the route of the command class", {
    log <- local_requests(function(req, i) json_response(list()))
    client <- OmopdbClient$new(host = "api.example")
    traces <- structure(list(), names = character())

    client$add_traces(omopdb_command$AddCohortTracesCommand$new(traces = traces))
    client$add_traces(omopdb_command$AddSpecimenTracesCommand$new(traces = traces))

    expect_equal(
        vapply(log$requests, function(req) req$url, ""),
        paste0("https://api.example/v1/add/", c("cohort_traces", "specimen_traces"))
    )
    expect_equal(body_json(log$requests[[1L]]), '{"traces":{}}')
})
