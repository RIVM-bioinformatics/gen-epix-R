#' Client of the OMOPDB application
#'
#' @description
#' Client of the OMOPDB service. It has the methods of [CommondbClient] and the
#' OMOPDB methods. Use `create_client("omopdb")` to create a configured client.
#' @export
OmopdbClient <- R6::R6Class(
    "OmopdbClient",
    inherit = CommondbClient,
    public = list(
        #' @description Create a client; the arguments are those of [BaseClient].
        #' @param ... Arguments of [CommondbClient].
        initialize = function(...) {
            super$initialize(...)
            private$crud_routes <- CRUD_ROUTES$omopdb
        },

        upload_persons = function(cmd) {
            response <- private$send_whole_command(
                cmd, "UploadPersonsCommand", "/upload/persons"
            )
            decode_object(omopdb_model$PersonBatchUploadResult, response)
        },

        retrieve_persons_by_query = function(cmd) {
            fields <- request_fields(cmd, "RetrievePersonsByQueryCommand", "person_query")
            response <- private$send_command(
                cmd, "POST", "/retrieve/person_ids_by_query", fields$person_query
            )
            decode_object(omopdb_model$PersonQueryResult, response)
        },

        retrieve_persons_by_id = function(cmd) {
            body <- request_fields(cmd, "RetrievePersonsByIdCommand", "person_ids")
            response <- private$send_command(cmd, "POST", "/retrieve/persons_by_ids", body)
            decode_many(omopdb_model$FullPerson, response)
        },

        retrieve_specimen_ids_by_cohort_ids = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveSpecimenIdsByCohortIdsCommand",
                c("cohort_definition_id", "cohort_ids")
            )
            response <- private$send_command(
                cmd, "POST", "/retrieve/specimen_ids_by_cohort_ids", body
            )
            decode_object(omopdb_model$SpecimenIdsByCohortResult, response)
        },

        add_traces = function(cmd) {
            cohorts <- inherits(cmd, "AddCohortTracesCommand")
            classname <- if (cohorts) "AddCohortTracesCommand" else "AddSpecimenTracesCommand"
            body <- request_fields(cmd, classname, "traces")
            path <- if (cohorts) "/add/cohort_traces" else "/add/specimen_traces"
            response <- private$send_command(cmd, "POST", path, body)
            decode_object(omopdb_model$TraceUpdateResult, response)
        }
    )
)
