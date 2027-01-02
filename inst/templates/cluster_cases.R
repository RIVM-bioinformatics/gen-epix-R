# Single linkage clustering of the cases of a CaseDB case type.
#
# Usage:
#   Rscript cluster_cases.R <case_type_id> <threshold> [output.csv] [column_code]
#
# The connection settings come from the CASEDB_* environment variables or a
# .env file. A token in .token.casedb replaces the client credentials. The
# column code selects the genetic distance column when the case type has more
# than one.

library(genepixR)

arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) < 2L) {
    stop("Usage: cluster_cases.R <case_type_id> <threshold> [output.csv] [column_code]")
}
case_type_id <- arguments[[1L]]
threshold <- as.numeric(arguments[[2L]])
output <- if (length(arguments) >= 3L) arguments[[3L]] else "clusters.csv"
column_code <- if (length(arguments) >= 4L) arguments[[4L]] else NULL
if (is.na(threshold)) {
    stop("The threshold must be a number.")
}

client <- create_client("casedb", token = resolve_token(NULL, NULL, "casedb"))

# Select the genetic distance column and its protocol.
case_type <- client$retrieve_complete_case_type(
    casedb_command$RetrieveCompleteCaseTypeCommand$new(case_type_id = case_type_id)
)
columns <- Filter(
    function(col) case_type$ref_cols[[col$ref_col_id]]$col_type == "GENETIC_DISTANCE",
    case_type$cols
)
codes <- vapply(columns, function(col) col$code, character(1))
if (!is.null(column_code)) {
    columns <- columns[codes == column_code]
}
if (length(columns) != 1L) {
    stop("Give one of these distance column codes: ", paste(codes, collapse = ", "))
}
column <- columns[[1L]]
protocol_id <- case_type$ref_cols[[column$ref_col_id]]$genetic_distance_protocol_id
max_distance <- case_type$genetic_distance_protocols[[protocol_id]]$seqdb_max_stored_distance
if (!is.null(max_distance) && threshold > max_distance) {
    stop("The threshold is more than the maximum stored distance ", max_distance, ".")
}

result <- client$retrieve_cases_by_query(
    casedb_command$RetrieveCasesByQueryCommand$new(
        case_query = casedb_model$CaseQuery$new(case_type_id = case_type_id)
    )
)
if (result$is_max_results_exceeded) {
    stop("The case type has more cases than the server returns for one query.")
}
case_ids <- result$case_ids

# One request takes at most 10000 cases. With more requests, each request must
# also return the distances to the cases of the other requests.
chunks <- split(case_ids, ceiling(seq_along(case_ids) / 10000))
distances <- unlist(lapply(chunks, function(ids) {
    client$retrieve_seq_distances_by_cases(
        casedb_command$RetrieveSeqDistancesByCasesCommand$new(
            case_type_id = case_type_id,
            case_ids = ids,
            genetic_distance_col_id = column$id,
            filter_other_cases = length(chunks) == 1L
        )
    )
}), recursive = FALSE, use.names = FALSE)

clusters <- single_linkage_clusters(distances, threshold)
without_distances <- length(setdiff(case_ids, clusters$case_id))
if (without_distances > 0L) {
    message(without_distances, " cases have no distances and are not clustered.")
}
utils::write.csv(clusters, output, row.names = FALSE)
message(
    nrow(clusters), " cases in ", length(unique(clusters$cluster_id)),
    " clusters written to ", output
)
