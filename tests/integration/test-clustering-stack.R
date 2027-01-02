# Compare single_linkage_clusters() with the SLINK tree of the server. Run it by
# hand from the repository root:
#
#   Rscript -e "testthat::test_file('tests/integration/test-clustering-stack.R', stop_on_failure = TRUE)"
#
# It needs a running CaseDB application (the CASEDB_* settings) and the
# variables GEN_EPIX_CASE_TYPE_ID and GEN_EPIX_DISTANCE_COL_CODE. Without these
# variables, it skips.

library(testthat)

# The clusters of the leaves of a Newick tree when it is cut at `threshold`. The
# height of a node is its largest path length to a leaf.
newick_clusters <- function(newick, threshold) {
    tokens <- regmatches(newick, gregexpr("[(),;]|[^(),;]+", newick))[[1L]]
    position <- 1L
    next_token <- function() {
        token <- tokens[[position]]
        position <<- position + 1L
        token
    }
    read_node <- function() {
        token <- next_token()
        children <- list()
        if (token == "(") {
            repeat {
                children <- c(children, list(read_node()))
                if (next_token() == ")") break
            }
            has_text <- position <= length(tokens) && !tokens[[position]] %in% c(",", ")", ";")
            token <- if (has_text) next_token() else ""
        }
        parts <- strsplit(token, ":", fixed = TRUE)[[1L]]
        list(
            name = if (length(parts) > 0L) parts[[1L]] else "",
            length = if (length(parts) > 1L) as.numeric(parts[[2L]]) else 0,
            children = children
        )
    }
    height <- function(node) {
        max(0, vapply(node$children, function(child) child$length + height(child), numeric(1)))
    }
    leaves <- function(node) {
        if (length(node$children) == 0L) node$name else unlist(lapply(node$children, leaves))
    }
    cut_node <- function(node) {
        if (height(node) <= threshold) {
            return(list(leaves(node)))
        }
        unlist(lapply(node$children, cut_node), recursive = FALSE)
    }
    cut_node(read_node())
}

# A partition as a sorted list of sorted groups.
partition <- function(groups) {
    groups <- lapply(unname(groups), sort)
    groups[order(vapply(groups, `[[`, character(1), 1L))]
}

case_type_id <- Sys.getenv("GEN_EPIX_CASE_TYPE_ID")
column_code <- Sys.getenv("GEN_EPIX_DISTANCE_COL_CODE")

test_that("single linkage clusters are equal to those of the server SLINK tree", {
    skip_if(
        !nzchar(case_type_id) || !nzchar(column_code),
        "GEN_EPIX_CASE_TYPE_ID or GEN_EPIX_DISTANCE_COL_CODE is not set"
    )
    root <- normalizePath(getwd())
    while (!file.exists(file.path(root, "DESCRIPTION"))) root <- dirname(root)
    pkgload::load_all(root, export_all = FALSE, helpers = FALSE, quiet = TRUE)

    client <- create_client("casedb", token = resolve_token(NULL, NULL, "casedb"))
    case_type <- client$retrieve_complete_case_type(
        casedb_command$RetrieveCompleteCaseTypeCommand$new(case_type_id = case_type_id)
    )
    column <- Filter(function(col) col$code == column_code, case_type$cols)[[1L]]
    case_ids <- client$retrieve_cases_by_query(casedb_command$RetrieveCasesByQueryCommand$new(
        case_query = casedb_model$CaseQuery$new(case_type_id = case_type_id)
    ))$case_ids
    distances <- client$retrieve_seq_distances_by_cases(
        casedb_command$RetrieveSeqDistancesByCasesCommand$new(
            case_type_id = case_type_id, case_ids = case_ids,
            genetic_distance_col_id = column$id
        )
    )
    tree <- client$retrieve_phylogenetic_tree_by_cases(
        casedb_command$RetrievePhylogeneticTreeByCasesCommand$new(
            case_type_id = case_type_id, case_ids = case_ids,
            genetic_distance_col_id = column$id, tree_algorithm = "SLINK"
        )
    )

    heights <- sort(unique(unlist(lapply(distances, function(row) row$distances))))
    thresholds <- c(0, heights[unique(round(seq(1, length(heights), length.out = 5)))])
    for (threshold in thresholds) {
        clusters <- single_linkage_clusters(distances, threshold)
        clusters <- clusters[clusters$case_id %in% tree$leaf_ids, ]
        expect_equal(
            partition(split(clusters$case_id, clusters$cluster_id)),
            partition(newick_clusters(tree$newick_repr, threshold)),
            info = paste("threshold", threshold)
        )
    }
})
