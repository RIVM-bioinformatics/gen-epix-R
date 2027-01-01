#' Single linkage clusters of cases
#'
#' @description
#' Two cases are in the same cluster when a chain of cases connects them, with a
#' distance of at most `threshold` between each pair of neighbors. This is single
#' linkage clustering cut at `threshold`.
#'
#' A missing distance means that the distance is more than the maximum stored
#' distance of the protocol, or that it was not calculated. Such a pair has no
#' connection. Thus, `threshold` must not be more than the maximum stored
#' distance.
#'
#' Distances to cases that are not in `distances` are ignored. Cases that failed
#' the requested quality control (`is_qc_excluded`) are not clustered.
#'
#' @param distances List of `CaseSeqDistance` objects, as returned by
#'   `retrieve_seq_distances_by_cases()`.
#' @param threshold Largest distance that connects two cases.
#' @return A data frame with the columns `case_id` and `cluster_id`. The
#'   clusters are numbered in the order of their first case.
#' @export
single_linkage_clusters <- function(distances, threshold) {
    if (!is_scalar_of(threshold, is.numeric) || threshold < 0) {
        stop("threshold must be a non-negative number.", call. = FALSE)
    }
    distances <- Filter(function(row) !isTRUE(row$is_qc_excluded), distances)
    ids <- vapply(distances, function(row) row$id, character(1))
    if (anyDuplicated(ids) > 0L) {
        stop("distances has more than one row for a case.", call. = FALSE)
    }

    parent <- seq_along(ids)
    find_root <- function(node) {
        while (parent[[node]] != node) {
            parent[[node]] <<- parent[[parent[[node]]]]
            node <- parent[[node]]
        }
        node
    }
    for (index in seq_along(distances)) {
        values <- distances[[index]]$distances
        near <- names(values)[!is.na(values) & values <= threshold]
        for (other in stats::na.omit(match(near, ids))) {
            first <- find_root(index)
            second <- find_root(other)
            if (first != second) {
                parent[[second]] <- first
            }
        }
    }
    roots <- vapply(seq_along(ids), find_root, integer(1))
    data.frame(case_id = ids, cluster_id = match(roots, unique(roots)))
}
