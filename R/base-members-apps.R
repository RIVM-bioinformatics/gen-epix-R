# Methods of the CaseDB and OMOPDB models, by Python class.

CaseTypeAccessAbac_methods <- list(
    has_any_rights = function() {
        self$add_case || self$remove_case || self$add_case_set ||
            self$remove_case_set || length(self$read_col_ids) > 0L ||
            length(self$write_col_ids) > 0L || self$read_case_set ||
            self$write_case_set
    },
    is_allowed = function(right, col_ids = NULL) {
        direct <- c(
            ADD_CASE = "add_case", REMOVE_CASE = "remove_case",
            ADD_CASE_SET = "add_case_set", REMOVE_CASE_SET = "remove_case_set",
            READ_CASE_SET = "read_case_set", WRITE_CASE_SET = "write_case_set"
        )
        if (right %in% names(direct)) {
            return(self[[direct[[right]]]])
        }
        if (!right %in% c("READ_CASE", "WRITE_CASE")) {
            stop("Unknown case right: ", right, call. = FALSE)
        }
        permitted <- if (right == "READ_CASE") self$read_col_ids else self$write_col_ids
        if (is.null(col_ids)) length(permitted) > 0L else all(col_ids %in% permitted)
    }
)

CaseTypeShareAbac_methods <- list(
    has_any_rights = function() {
        length(self$add_case_from_data_collection_ids) > 0L ||
            length(self$remove_case_from_data_collection_ids) > 0L ||
            length(self$add_case_set_from_data_collection_ids) > 0L ||
            length(self$remove_case_set_from_data_collection_ids) > 0L
    }
)

CaseOmopdbCohortTrace_methods <- list(
    is_null = function() {
        identical(self$cohort_id, NULL_ID) && identical(self$cohort_definition_id, NULL_ID)
    }
)

ref_data_filter <- function(access, field_name, members) {
    if (access$is_full_access) {
        return(NULL)
    }
    common_UuidSetFilter$new(key = field_name, members = members)
}

RefDataAccess_methods <- list(
    get_case_type_filter = function(field_name) {
        ref_data_filter(self, field_name, self$case_type_ids)
    },
    get_case_type_set_filter = function(field_name) {
        ref_data_filter(self, field_name, self$case_type_set_ids)
    },
    get_col_filter = function(field_name) ref_data_filter(self, field_name, self$col_ids),
    get_col_set_filter = function(field_name) {
        ref_data_filter(self, field_name, self$col_set_ids)
    },
    get_dim_filter = function(field_name) ref_data_filter(self, field_name, self$dim_ids),
    get_ref_col_filter = function(field_name) {
        ref_data_filter(self, field_name, self$ref_col_ids)
    },
    get_ref_dim_filter = function(field_name) {
        ref_data_filter(self, field_name, self$ref_dim_ids)
    }
)

CaseBatchForUpload_methods <- list(
    has_samples = function() {
        any_of(self$cases, function(x) length(x$read_sets) > 0L || length(x$seqs) > 0L)
    }
)

CaseBatchForUpload_active <- list(
    has_read_sets = function(value) {
        if (!missing(value)) read_only()
        has_items(self$cases, "read_sets")
    },
    has_seqs = function(value) {
        if (!missing(value)) read_only()
        has_items(self$cases, "seqs")
    }
)

CaseUploadResult_methods <- list(
    get_errors = function() {
        nested_errors(self, logs_with(self, "ERROR"), c("identifiers", "read_sets", "seqs"))
    }
)

PersonUploadResult_methods <- list(
    get_errors = function() {
        nested_errors(
            self, logs_with(self, "ERROR"),
            c(
                "identifiers", "specimens", "observations", "measurements",
                "measurement_relations"
            )
        )
    }
)

PersonBatchForUpload_active <- list(
    has_specimens = function(value) {
        if (!missing(value)) read_only()
        has_items(self$persons, "specimens")
    },
    has_observations = function(value) {
        if (!missing(value)) read_only()
        has_items(self$persons, "observations")
    },
    has_measurements = function(value) {
        if (!missing(value)) read_only()
        has_items(self$persons, "measurements")
    }
)

# The number of persons with each number of items, named by that number.
item_distribution <- function(persons, field) {
    counts <- table(vapply(persons, function(x) length(x[[field]]), integer(1)))
    stats::setNames(as.integer(counts), names(counts))
}

PersonBatchForUpload_methods <- list(
    total_persons = function() length(self$persons),
    total_specimens = function() n_items(self$persons, "specimens"),
    total_observations = function() n_items(self$persons, "observations"),
    total_measurements = function() n_items(self$persons, "measurements"),
    specimen_distribution = function() item_distribution(self$persons, "specimens"),
    observation_distribution = function() item_distribution(self$persons, "observations"),
    measurement_distribution = function() item_distribution(self$persons, "measurements"),
    upload_summary = function() {
        list(
            totals = list(
                persons = self$total_persons(),
                specimens = self$total_specimens(),
                observations = self$total_observations(),
                measurements = self$total_measurements()
            ),
            distributions = list(
                specimens = self$specimen_distribution(),
                observations = self$observation_distribution(),
                measurements = self$measurement_distribution()
            )
        )
    }
)
