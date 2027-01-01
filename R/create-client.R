#' Create a client of a running Gen-EpiX application
#'
#' @description
#' The counterpart of the Python `create_client()`. The connection settings come
#' from the `<APP>_*` environment variables or a `.env` file, see
#' [load_client_settings()]. By default the client uses the OAuth2
#' client-credentials flow. Pass `token` or `token_provider` to act as another,
#' for example human, user. Creating a client makes no request.
#'
#' @param app Application name: `casedb`, `seqdb`, `omopdb` or `commondb`.
#' @param token Fixed bearer token.
#' @param token_provider Function that returns a bearer token, called when a
#'   token is needed or after a 401 response, such as [token_file_provider()] or
#'   [browser_token_provider()].
#' @param retry_policy Optional [RetryPolicy]; without it nothing is retried.
#' @param settings [ClientSettings]; loaded from the environment when `NULL`.
#' @return A client of the application.
#' @examples
#' \dontrun{
#' client <- create_client("casedb")
#' client$retrieve_own_user(casedb_command$RetrieveOwnUserCommand$new())
#' }
#' @export
create_client <- function(app, token = NULL, token_provider = NULL,
                          retry_policy = NULL, settings = NULL) {
    app <- parse_app(app)
    if (!is.null(token) && !is.null(token_provider)) {
        stop("Provide either token or token_provider, not both.", call. = FALSE)
    }
    if (!is.null(token)) {
        static_token <- token
        token_provider <- function() static_token
    }
    if (is.null(settings)) {
        settings <- load_client_settings(app)
    }
    client_class <- switch(app,
        casedb = CasedbClient,
        seqdb = SeqdbClient,
        omopdb = OmopdbClient,
        commondb = CommondbClient
    )
    client <- client_class$new(
        host = settings$host,
        port = settings$port,
        protocol = settings$protocol,
        ssl_cert_file = settings$ssl_cert_file,
        disable_ssl_verification = settings$disable_ssl_verification,
        default_request_timeout = settings$default_request_timeout,
        retry_policy = retry_policy,
        auth = auth_from_settings(settings, token_provider)
    )
    timeouts <- DEFAULT_HTTP_TIMEOUTS[[app]]
    for (command_name in names(timeouts)) {
        client$set_timeout(command_name, timeouts[[command_name]])
    }
    client
}
