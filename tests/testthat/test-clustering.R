case_uuid <- function(i) sprintf("00000000-0000-4000-8000-%012d", i)

distance_row <- function(id, distances, ...) {
    casedb_model$CaseSeqDistance$new(id = id, distances = as.list(distances), ...)
}

sorted_partition <- function(groups) {
    groups <- lapply(unname(groups), sort)
    groups[order(vapply(groups, `[[`, character(1), 1L))]
}

test_that("single linkage clusters are equal to those of hclust", {
    set.seed(42)
    n <- 40L
    distance <- round(as.matrix(stats::dist(matrix(stats::runif(2L * n), n))) * 100)
    ids <- vapply(seq_len(n), case_uuid, "")
    # Pairs above the maximum stored distance are not returned by the server.
    max_stored <- 30
    rows <- lapply(seq_len(n), function(i) {
        keep <- setdiff(which(distance[i, ] <= max_stored), i)
        distance_row(ids[[i]], stats::setNames(distance[i, keep], ids[keep]))
    })
    tree <- stats::hclust(stats::as.dist(distance), method = "single")

    for (threshold in c(0, 5, 10, 15, 30)) {
        clusters <- single_linkage_clusters(rows, threshold)
        expect_equal(clusters$case_id, ids)
        expect_equal(
            sorted_partition(split(clusters$case_id, clusters$cluster_id)),
            sorted_partition(split(ids, stats::cutree(tree, h = threshold))),
            info = paste("threshold", threshold)
        )
    }
})

test_that("only requested cases that pass quality control are clustered", {
    a <- case_uuid(1)
    b <- case_uuid(2)
    other <- case_uuid(3)
    failed <- case_uuid(4)
    rows <- list(
        distance_row(a, stats::setNames(c(1, 1), c(other, failed))),
        distance_row(b, stats::setNames(c(1, 1), c(other, failed))),
        distance_row(failed, stats::setNames(c(1, 1), c(a, b)), is_qc_excluded = TRUE)
    )
    clusters <- single_linkage_clusters(rows, 2)
    expect_equal(clusters, data.frame(case_id = c(a, b), cluster_id = 1:2))
    expect_equal(nrow(single_linkage_clusters(list(), 2)), 0L)
    expect_error(single_linkage_clusters(rows, -1), "threshold")
})
