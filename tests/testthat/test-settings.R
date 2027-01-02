test_that("settings come from the environment and the .env file", {
    directory <- withr::local_tempdir()
    env_file <- file.path(directory, ".env")
    writeLines(c(
        "# comment",
        "CASEDB_PORT=8000",
        "export CASEDB_HOST=\"from-file\"",
        "CASEDB_OAUTH_CLIENT_ID=client # inline comment",
        "CASEDB_OAUTH_CLIENT_SECRET=file-secret",
        "CASEDB_OAUTH_SCOPE=api",
        "CASEDB_OAUTH_DISCOVERY_URL=https://idp.example/.well-known/openid-configuration",
        "CASEDB_DISABLE_SSL_VERIFICATION=yes"
    ), env_file)
    # Settings of the machine that runs the test must not leak into it.
    ambient <- grep("^CASEDB_", names(Sys.getenv()), value = TRUE)
    withr::local_envvar(stats::setNames(rep(NA, length(ambient)), ambient))
    withr::local_envvar(CASEDB_HOST = "from-env", CASEDB_PORT = "", CASEDB_OAUTH_CLIENT_SECRET = "")

    settings <- load_client_settings("casedb", env_file)

    expect_equal(settings$host, "from-env")
    expect_equal(settings$port, 8000L)
    expect_equal(settings$oauth_client_id, "client")
    expect_true(settings$disable_ssl_verification)
    expect_equal(settings$oauth_client_secret(), "file-secret")
    expect_s3_class(genepixR:::auth_from_settings(settings), "ClientCredentialsAuth")
})

test_that("missing settings are reported by name", {
    withr::local_envvar(SEQDB_PORT = "")
    expect_error(load_client_settings("seqdb", tempfile()), "SEQDB_PORT")
    settings <- ClientSettings$new(port = 1)
    expect_error(
        genepixR:::auth_from_settings(settings),
        "oauth_client_id, oauth_client_secret, oauth_scope, oauth_discovery_url"
    )
    expect_s3_class(
        genepixR:::auth_from_settings(settings, token_provider = function() "t"),
        "TokenProviderAuth"
    )
    expect_null(genepixR:::auth_from_settings(ClientSettings$new(port = 1, auth_protocol = "none")))
})
