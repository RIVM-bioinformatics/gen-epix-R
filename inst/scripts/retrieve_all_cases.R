#!/usr/bin/env Rscript

# Retrieve all visible cases of a case type and save them as an RDS file.
#
# Usage: Rscript retrieve_all_cases.R <case-type-id> <output-rds>
#
# The connection settings come from the CASEDB_* environment variables or a
# .env file. The token is GEN_EPIX_ACCESS_TOKEN, a .token.casedb file, or a
# browser login at GEN_EPIX_LOGIN_URL; without these, the client credentials.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
    stop("Usage: Rscript retrieve_all_cases.R <case-type-id> <output-rds>", call. = FALSE)
}
case_type_id <- args[[1L]]
output_path <- args[[2L]]

library(genepixR)

token <- resolve_token(Sys.getenv("GEN_EPIX_ACCESS_TOKEN"), NULL, "casedb")
login_url <- Sys.getenv("GEN_EPIX_LOGIN_URL")
token_provider <- if (is.null(token) && nzchar(login_url)) browser_token_provider(login_url)
client <- create_client("casedb", token = token, token_provider = token_provider)

result <- client$retrieve_cases_by_query(
    casedb_command$RetrieveCasesByQueryCommand$new(
        case_query = casedb_model$CaseQuery$new(case_type_id = case_type_id)
    )
)
if (result$is_max_results_exceeded) {
    stop(
        "The case type has more cases than one query returns, ",
        "so the output would be incomplete.",
        call. = FALSE
    )
}

cases <- if (length(result$case_ids) == 0L) {
    list()
} else {
    client$retrieve_cases_by_id(
        casedb_command$RetrieveCasesByIdCommand$new(
            case_type_id = case_type_id, case_ids = result$case_ids
        )
    )
}

# Plain lists stay readable with later versions of the package.
saveRDS(lapply(cases, function(case) case$to_list()), output_path)
cat("Retrieved", length(result$case_ids), "cases to", output_path, "\n")
