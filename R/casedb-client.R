#' Client of the CaseDB application
#'
#' @description
#' Client of the CaseDB service. It has the methods of [CommondbClient] and the
#' CaseDB methods. Use `create_client("casedb")` to create a configured client.
#' @export
CasedbClient <- R6::R6Class(
    "CasedbClient",
    inherit = CommondbClient,
    public = list(
        #' @description Create a client; the arguments are those of [BaseClient].
        #' @param ... Arguments of [CommondbClient].
        initialize = function(...) {
            super$initialize(...)
            private$crud_routes <- CRUD_ROUTES$casedb
        },

        retrieve_case_omopdb_cohort_traces_by_case_type = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveCaseOmopdbCohortTracesByCaseTypeCommand",
                c("case_type_id", "include_missing")
            )
            response <- private$send_command(
                cmd, "POST", "/retrieve/case_omopdb_cohort_traces_by_case_type", body
            )
            decode_many(casedb_model$CaseOmopdbCohortTrace, response)
        },

        retrieve_cases_by_query = function(cmd) {
            fields <- request_fields(cmd, "RetrieveCasesByQueryCommand", "case_query")
            response <- private$send_command(
                cmd, "POST", "/retrieve/case_ids_by_query", fields$case_query
            )
            decode_object(casedb_model$CaseQueryResult, response)
        },

        upload_cases = function(cmd) {
            fields <- names(casedb_command$UploadCasesCommand$field_specs)
            body <- request_fields(cmd, "UploadCasesCommand", fields)
            response <- private$send_command(cmd, "POST", "/upload/cases", body)
            decode_object(casedb_model$CaseBatchUploadResult, response)
        },

        update_case_created_in_data_collection = function(cmd) {
            body <- request_fields(
                cmd, "UpdateCaseCreatedInDataCollectionCommand",
                c("case_ids", "target_created_in_data_collection_id")
            )
            response <- private$send_command(
                cmd, "POST", "/update_case_created_in_data_collection", body
            )
            as.character(unlist(response, use.names = FALSE))
        },

        case_type_set_case_type_update_association = function(cmd) {
            private$update_association(
                cmd, "CaseTypeSetCaseTypeUpdateAssociationCommand",
                "/case_type_sets", "/case_types", "case_type_set_members",
                casedb_model$CaseTypeSetMember
            )
        },

        col_set_col_update_association = function(cmd) {
            private$update_association(
                cmd, "ColSetColUpdateAssociationCommand",
                "/col_sets", "/cols", "col_set_members", casedb_model$ColSetMember
            )
        },

        retrieve_complete_case_type = function(cmd) {
            fields <- request_fields(cmd, "RetrieveCompleteCaseTypeCommand", "case_type_id")
            response <- private$send_command(cmd, "GET", "/complete_case_types", query = fields)
            decode_object(casedb_model$CompleteCaseType, response)
        },

        retrieve_ref_data_access = function(cmd) {
            request_fields(cmd, "RetrieveRefDataAccessCommand")
            response <- private$send_command(cmd, "GET", "/retrieve/ref_data_access")
            decode_object(casedb_model$RefDataAccess, response)
        },

        create_case_set = function(cmd) {
            body <- request_fields(
                cmd, "CreateCaseSetCommand", c("case_set", "data_collection_ids", "case_ids")
            )
            response <- private$send_command(cmd, "POST", "/create/case_set", body)
            decode_object(casedb_model$CaseSet, response)
        },

        retrieve_case_type_stats = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveCaseTypeStatsCommand",
                c("case_type_ids", "datetime_range_filter")
            )
            response <- private$send_command(cmd, "POST", "/retrieve/case_type_stats", body)
            decode_many(casedb_model$CaseStats, response)
        },

        retrieve_case_set_stats = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveCaseSetStatsCommand",
                c("case_set_ids", "datetime_range_filter")
            )
            response <- private$send_command(cmd, "POST", "/retrieve/case_set_stats", body)
            decode_many(casedb_model$CaseStats, response)
        },

        retrieve_cases_by_id = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveCasesByIdCommand", c("case_type_id", "case_ids")
            )
            response <- private$send_command(cmd, "POST", "/retrieve/cases_by_ids", body)
            decode_many(casedb_model$Case, response)
        },

        retrieve_case_rights = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveCaseRightsCommand", c("case_type_id", "case_ids")
            )
            response <- private$send_command(cmd, "POST", "/retrieve/case_rights", body)
            decode_many(casedb_model$CaseRights, response)
        },

        retrieve_case_set_rights = function(cmd) {
            fields <- request_fields(cmd, "RetrieveCaseSetRightsCommand", "case_set_ids")
            response <- private$send_command(
                cmd, "POST", "/retrieve/case_set_rights", fields$case_set_ids
            )
            decode_many(casedb_model$CaseSetRights, response)
        },

        retrieve_phylogenetic_tree_by_cases = function(cmd) {
            fields <- request_fields(
                cmd, "RetrievePhylogeneticTreeByCasesCommand",
                c(
                    "case_type_id", "genetic_distance_col_id", "tree_algorithm", "case_ids",
                    "allowed_qc_results"
                )
            )
            names(fields)[names(fields) == "tree_algorithm"] <- "tree_algorithm_code"
            response <- private$send_command(cmd, "POST", "/calculate/phylogenetic_tree", fields)
            decode_object(casedb_model$PhylogeneticTree, response)
        },

        retrieve_seq_distances_by_cases = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveSeqDistancesByCasesCommand",
                c(
                    "case_type_id", "case_ids", "genetic_distance_col_id",
                    "filter_other_cases", "allowed_qc_results"
                )
            )
            response <- private$send_command(
                cmd, "POST", "/retrieve/seq_distances_by_cases", body
            )
            decode_many(casedb_model$CaseSeqDistance, response)
        },

        retrieve_similar_cases = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveSimilarCasesCommand",
                c("case_type_id", "case_ids", "genetic_distance_col_id", "max_distance")
            )
            response <- private$send_command(cmd, "POST", "/retrieve/similar_cases", body)
            decode_object(casedb_model$RetrieveSimilarCasesReturnValue, response)
        },

        retrieve_genetic_sequence_fasta_by_case = function(cmd, on_chunk = NULL) {
            fields <- request_fields(
                cmd, "RetrieveGeneticSequenceFastaByCaseCommand",
                c("case_type_id", "genetic_sequence_col_id", "case_ids")
            )
            # The endpoint takes the token as a form field, not as a header.
            authorization <- or_else(private$auth_headers()$Authorization, "")
            form <- list(
                token = sub("^Bearer ", "", authorization),
                case_type_id = fields$case_type_id,
                genetic_sequence_col_id = fields$genetic_sequence_col_id,
                case_ids = as.character(unlist(fields$case_ids)),
                file_name = "cases.fasta"
            )
            private$send_stream(
                class(cmd)[[1L]], "POST", "/retrieve/genetic_sequence/fasta",
                form = form, on_chunk = on_chunk
            )
        },

        create_file_for_read_set = function(cmd) {
            members <- c("is_fwd", "file_format", "file_compression")
            fields <- request_fields(
                cmd, "CreateFileForReadSetCommand", c("case_id", "col_id", members),
                raw = "file_content"
            )
            private$create_file_for_col(cmd, "/create_file_for_read_set", fields, members)
        },

        create_file_for_seq = function(cmd) {
            members <- c("file_format", "file_compression")
            fields <- request_fields(
                cmd, "CreateFileForSeqCommand", c("case_id", "col_id", members),
                raw = "file_content"
            )
            private$create_file_for_col(cmd, "/create_file_for_seq", fields, members)
        },

        retrieve_protocols = function(cmd) {
            request_fields(cmd, "RetrieveProtocolsCommand", "protocol_type")
            path <- if (cmd$protocol_type == "ASSEMBLY") {
                "/retrieve/assembly_protocols"
            } else {
                "/retrieve/sequencing_protocols"
            }
            decode_many(casedb_model$Protocol, private$send_command(cmd, "GET", path))
        },

        retrieve_is_own_cases = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveIsOwnCasesCommand", c("case_type_id", "case_ids")
            )
            named_logical(private$send_command(cmd, "POST", "/retrieve/is_own_cases", body))
        },

        disease_etiological_agent_update_association = function(cmd) {
            private$update_association(
                cmd, "DiseaseEtiologicalAgentUpdateAssociationCommand",
                "/diseases", "/etiological_agents", "etiologies", casedb_model$Etiology
            )
        }
    ),
    private = list(
        create_file_for_col = function(cmd, route, fields, members) {
            content <- openssl::base64_encode(cmd$file_content)
            path <- paste(
                route, path_segment(fields$case_id), path_segment(fields$col_id), sep = "/"
            )
            private$send_command(
                cmd, "POST", path, c(list(file_content = content), fields[members])
            )
        }
    )
)
