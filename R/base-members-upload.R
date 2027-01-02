# Methods of the upload models, by Python class. A batch holds its parents in
# the field PARENTS_FOR_UPLOAD_FIELD_NAME; indices are R indices, from 1.

rebuild_with_parents <- function(batch, parents, id = NULL, created_at = NULL) {
    result <- batch$clone()
    field <- class_by_name(batch$class_id())$constants$PARENTS_FOR_UPLOAD_FIELD_NAME
    result[[field]] <- parents
    result$id <- or_else(id, new_uuid())
    result$created_at <- or_else(created_at, utc_now())
    # SampleBatchForUpload keeps only the reference data of its samples.
    if (is.function(result$trim_alleles)) {
        result$trim_alleles()
        result$trim_protocols()
        result$trim_seq_categories()
    }
    result
}

check_mergeable <- function(generator, batches) {
    if (length(batches) == 0L) {
        stop("Cannot merge an empty list of batches.", call. = FALSE)
    }
    for (batch in batches) {
        if (!identical(batch$class_id(), generator$class_id)) {
            stop(
                "Cannot merge a batch of type ", class(batch)[[1L]],
                " as a ", generator$classname, ".",
                call. = FALSE
            )
        }
    }
}

all_parents <- function(batches) {
    unlist(lapply(batches, function(batch) batch$get_parents_for_upload()), recursive = FALSE)
}

child_field_names <- function(constants) {
    class_by_name(constants$PARENT_FOR_UPLOAD_CLASS)$constants$CHILD_FIELD_NAMES
}

status_counts <- function(result) {
    statuses <- class_by_name(result$class_id())$field_specs$status$type$values
    stats::setNames(integer(length(statuses)), statuses)
}

count_status <- function(counts, results) {
    for (result in results) {
        counts[[result$status]] <- counts[[result$status]] + 1L
    }
    counts
}

identifier_results <- function(result) or_else(result$get_identifier_upload_results(), list())

# The codes of the data issues of the given types, as one text.
data_issue_codes <- function(result, types) {
    codes <- unlist(lapply(result$data_issues, function(issue) {
        if (issue$data_issue_type %in% types) issue$code
    }))
    paste(code_point_sort(unique(codes)), collapse = ", ")
}

DATA_ISSUE_ERRORS <- c("CONFLICT", "INVALID", "UNAUTHORIZED")
DATA_ISSUE_WARNINGS <- "MISSING"
DATA_ISSUE_INFOS <- c("DERIVED", "TRANSFORMED")

# The errors of a result and of the results in some of its fields.
nested_errors <- function(result, own, fields) {
    for (field in fields) {
        for (child in result[[field]]) {
            own <- c(own, child$get_errors())
        }
    }
    own
}

UploadResult_methods <- list(
    get_identifier_upload_results = function() NULL
)

UploadResultWithIdentifiers_methods <- list(
    get_identifier_upload_results = function() self$identifiers,
    propagate_identifier_failures = function() {
        if (self$status == "FAILED" || self$has_log_code("d8f21b6a")) {
            return(invisible(NULL))
        }
        n_failed <- sum(vapply(
            or_else(self$identifiers, list()),
            function(x) x$status == "FAILED", logical(1)
        ))
        if (n_failed > 0L) {
            self$add_error("d8f21b6a", paste0(
                n_failed, " identifier(s) failed verification; see nested results for details."
            ))
        }
        invisible(NULL)
    }
)

BaseBatchForUpload_methods <- list(
    get_all_children_for_upload = function(child_model_class) {
        name <- if (inherits(child_model_class, "R6ClassGenerator")) {
            child_model_class$class_id
        } else {
            child_model_class
        }
        parent_class <- class_by_name(private$.constants$PARENT_FOR_UPLOAD_CLASS)
        field <- parent_class$constants$CHILDREN_FIELD_NAME_MAP[[name]]
        if (is.null(field)) {
            stop("Unknown child model class: ", name, call. = FALSE)
        }
        unlist(
            lapply(self$get_parents_for_upload(), function(parent) parent[[field]]),
            recursive = FALSE
        )
    },
    get_n_parents = function() length(self$get_parents_for_upload()),
    get_parents_for_upload = function() {
        self[[private$.constants$PARENTS_FOR_UPLOAD_FIELD_NAME]]
    },
    subset = function(predicate, id = NULL, created_at = NULL) {
        parents <- Filter(predicate, self$get_parents_for_upload())
        rebuild_with_parents(self, parents, id, created_at)
    },
    subset_by_index = function(indices, id = NULL, created_at = NULL) {
        parents <- self$get_parents_for_upload()
        size <- length(parents)
        # R indices: positive ones select and negative ones exclude.
        if (!is.numeric(indices) || any(
            is.na(indices) | indices != round(indices) | indices == 0 | abs(indices) > size
        )) {
            stop("indices must be whole numbers from 1 to ", size, ".", call. = FALSE)
        }
        rebuild_with_parents(self, parents[indices], id, created_at)
    }
)

BaseBatchForUpload_class_methods <- list(
    get_parent_class = function(cls) class_by_name(cls$constants$PARENT_FOR_UPLOAD_CLASS),
    merge = function(cls, batches, id = NULL, created_at = NULL) {
        check_mergeable(cls, batches)
        rebuild_with_parents(batches[[1L]], all_parents(batches), id, created_at)
    }
)

BaseBatchUploadResult_methods <- list(
    get_parent_results = function() {
        batch_class <- class_by_name(private$.constants$BATCH_FOR_UPLOAD_CLASS)
        self[[batch_class$constants$PARENTS_FOR_UPLOAD_FIELD_NAME]]
    },
    get_status_count = function(include_self = TRUE) {
        counts <- status_counts(self)
        if (include_self) counts <- count_status(counts, list(self))
        for (parent in self$get_parent_results()) {
            counts <- counts + parent$get_status_count(include_self = TRUE)[names(counts)]
        }
        counts
    },
    resolve_status = function() {
        if (self$status != "PENDING") {
            return(invisible(NULL))
        }
        counts <- self$get_status_count(include_self = FALSE)
        total <- sum(counts)
        if (total == 0L || counts[["SKIPPED"]] == total) {
            self$status <- "SKIPPED"
        } else if (counts[["CREATED"]] == total) {
            self$status <- "CREATED"
        } else if (counts[["UPDATED"]] == total) {
            self$status <- "UPDATED"
        } else if (counts[["FAILED"]] > 0L) {
            self$add_error("1f8d4c65", paste0(
                counts[["FAILED"]],
                " item(s) in the batch failed verification or upload; ",
                "see nested results for details."
            ))
        } else {
            self$status <- "PROCESSED"
        }
        invisible(NULL)
    }
)

ParentForUpload_methods <- list(
    get_identifiers = function() self$identifiers,
    get_parent = function() self[[private$.constants$PARENT_FIELD_NAME]],
    replace_child_id = function(child_for_upload, new_id) {
        constants <- private$.constants
        child_class <- child_for_upload$class_id()
        upload_classes <- unlist(constants$CHILD_FOR_UPLOAD_CLASS_MAP)
        targets <- c(child_class, names(upload_classes)[upload_classes == child_class])
        id_field <- constants$CHILD_ID_FIELD_MAP[[child_class]]
        old_id <- child_for_upload[[id_field]]
        child_for_upload[[id_field]] <- new_id
        links_map <- constants$CHILD_INTRA_PARENT_LINKS_MAP
        for (from_class in names(links_map)) {
            for (field in names(links_map[[from_class]])) {
                if (!links_map[[from_class]][[field]] %in% targets) next
                children <- self[[constants$CHILDREN_FIELD_NAME_MAP[[from_class]]]]
                for (child in children) {
                    if (identical(child[[field]], old_id)) child[[field]] <- new_id
                }
            }
        }
        invisible(NULL)
    }
)

ParentForUpload_class_methods <- list(
    get_child_order = function(cls) lapply(cls$constants$CHILD_ORDER, class_by_name)
)

ParentUploadResult_methods <- list(
    convert_status = function(from_status, to_status) {
        convert <- function(result) {
            if (result$status == from_status) result$status <- to_status
        }
        convert(self)
        for (field in child_field_names(private$.constants)) {
            for (child in self[[field]]) {
                convert(child)
                lapply(identifier_results(child), convert)
            }
        }
        lapply(self$identifiers, convert)
        invisible(NULL)
    },
    get_error_data_issues = function() {
        Filter(
            function(issue) issue$data_issue_type %in% DATA_ISSUE_ERRORS,
            self$data_issues
        )
    },
    get_status_count = function(include_self = TRUE) {
        counts <- status_counts(self)
        if (include_self) counts <- count_status(counts, list(self))
        for (field in child_field_names(private$.constants)) {
            for (child in self[[field]]) {
                counts <- count_status(counts, c(list(child), identifier_results(child)))
            }
        }
        count_status(counts, self$identifiers)
    },
    mark_rolled_back = function(include_children = TRUE) {
        results <- c(list(self), self$identifiers)
        if (include_children) {
            for (field in child_field_names(private$.constants)) {
                for (child in self[[field]]) {
                    results <- c(results, list(child), identifier_results(child))
                }
            }
        }
        for (result in results) {
            if (result$status %in% c("CREATED", "UPDATED", "DELETED")) {
                result$add_error("70eb9e8b", paste0(
                    "Rolled back after another item in the batch failed; was ",
                    result$status
                ))
            }
        }
        invisible(NULL)
    },
    propagate_child_failures = function() {
        fields <- child_field_names(private$.constants)
        for (field in fields) {
            for (child in self[[field]]) {
                if (is.function(child$propagate_identifier_failures)) {
                    child$propagate_identifier_failures()
                }
            }
        }
        if (self$status == "FAILED" || self$has_log_code("6a1f3d0c")) {
            return(invisible(NULL))
        }
        n_failed <- self$get_status_count(include_self = FALSE)[["FAILED"]]
        if (n_failed > 0L) {
            self$add_error("6a1f3d0c", paste0(
                n_failed,
                " nested item(s) failed verification or upload; see nested results for details."
            ))
        }
        invisible(NULL)
    },
    update_status_with_data_issues = function() {
        codes <- data_issue_codes(self, DATA_ISSUE_ERRORS)
        if (nzchar(codes)) self$add_error("d3f5c1a2", paste("Data has errors:", codes))
        codes <- data_issue_codes(self, DATA_ISSUE_WARNINGS)
        if (nzchar(codes)) self$add_warning("b4e6d2c3", paste("Data has warnings:", codes))
        codes <- data_issue_codes(self, DATA_ISSUE_INFOS)
        if (nzchar(codes)) self$add_info("c5d7e8f9", paste("Data has info:", codes))
        invisible(NULL)
    }
)

ParentUploadResult_class_methods <- list(
    get_child_results_field_names = function(cls) child_field_names(cls$constants)
)
