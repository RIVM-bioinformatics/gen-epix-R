# Helpers shared by the test files.

# A client that exposes the transport methods.
TransportClient <- R6::R6Class(
    "TransportClient",
    inherit = BaseClient,
    public = list(
        send_request = function(...) private$send(...),
        stream_request = function(...) private$send_stream(...)
    )
)

transport_client <- function(...) {
    TransportClient$new(host = "api.example", port = 8000, default_route_prefix = "/v1", ...)
}

# Mock HTTP responses for the calling test and record the requests.
local_requests <- function(respond, env = parent.frame()) {
    log <- new.env()
    log$requests <- list()
    httr2::local_mocked_responses(
        function(req) {
            log$requests[[length(log$requests) + 1L]] <- req
            respond(req, length(log$requests))
        },
        env = env
    )
    log
}

json_response <- function(body = list(), status = 200L) {
    httr2::response_json(status_code = status, body = body)
}

request_header <- function(req, name) {
    httr2::req_get_headers(req, redacted = "reveal")[[name]]
}

body_json <- function(req) {
    as.character(jsonlite::toJSON(httr2::req_get_body(req), auto_unbox = TRUE, null = "null"))
}

commondb_client <- function(...) CommondbClient$new(host = "api.example", ...)

jwt <- function(claims) {
    encode <- function(x) {
        jsonlite::base64url_enc(charToRaw(as.character(jsonlite::toJSON(x, auto_unbox = TRUE))))
    }
    paste(encode(list(alg = "none")), encode(claims), "signature", sep = ".")
}
