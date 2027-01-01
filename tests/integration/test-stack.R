# Integration test against a running CaseDB. Run it by hand from the repository
# root:
#
#   GEN_EPIX_RUN_INTEGRATION=true Rscript -e \
#       "testthat::test_file('tests/integration/test-stack.R', stop_on_failure = TRUE)"
#
# The CASEDB_* settings select the application; unset settings get the values of
# the docker-compose.sql.idp.yml stack of gen-epix-api. Set GEN_EPIX_LOGIN_URL
# to use a browser login instead of the client credentials. The user must be
# able to create, update and delete organization sets.

library(testthat)

defaults <- c(
    CASEDB_HOST = "localhost", CASEDB_PORT = "8000", CASEDB_PROTOCOL = "HTTP",
    CASEDB_OAUTH_DISCOVERY_URL = "http://localhost:8080/.well-known/openid-configuration",
    CASEDB_OAUTH_CLIENT_ID = "mock", CASEDB_OAUTH_CLIENT_SECRET = "mock",
    CASEDB_OAUTH_SCOPE = "openid"
)

test_that("the client works against a running CaseDB", {
    skip_if(
        !identical(Sys.getenv("GEN_EPIX_RUN_INTEGRATION"), "true"),
        "GEN_EPIX_RUN_INTEGRATION is not true"
    )
    root <- normalizePath(getwd())
    while (!file.exists(file.path(root, "DESCRIPTION"))) root <- dirname(root)
    pkgload::load_all(root, export_all = FALSE, helpers = FALSE, quiet = TRUE)
    unset <- defaults[!nzchar(Sys.getenv(names(defaults)))]
    if (length(unset) > 0L) do.call(Sys.setenv, as.list(unset))

    login_url <- Sys.getenv("GEN_EPIX_LOGIN_URL")
    client <- create_client(
        "casedb",
        token_provider = if (nzchar(login_url)) browser_token_provider(login_url)
    )
    user <- client$retrieve_own_user(casedb_command$RetrieveOwnUserCommand$new())
    expect_true(nzchar(user$key))
    permissions <- client$retrieve_own_permissions(
        casedb_command$RetrieveOwnPermissionsCommand$new()
    )
    expect_gt(length(permissions), 0L)

    sets <- function(...) client$crud(casedb_command$OrganizationSetCrudCommand$new(...))
    name <- paste("R integration test", format(Sys.time(), "%Y%m%d%H%M%OS3"))
    created <- sets(operation = "CREATE_ONE", objs = list(name = name))
    on.exit(try(sets(operation = "DELETE_ONE", obj_ids = created$id), silent = TRUE))
    expect_equal(sets(operation = "READ_ONE", obj_ids = created$id)$name, name)
    created$description <- "Updated"
    expect_equal(sets(operation = "UPDATE_ONE", objs = created)$description, "Updated")
    expect_equal(sets(operation = "DELETE_ONE", obj_ids = created$id), created$id)
    expect_error(sets(operation = "READ_ONE", obj_ids = created$id), class = "genepix_remote_error")

    case_sets <- client$crud(casedb_command$CaseSetCrudCommand$new(operation = "READ_ALL"))
    message("Case sets: ", length(case_sets))
    expect_type(case_sets, "list")
})
