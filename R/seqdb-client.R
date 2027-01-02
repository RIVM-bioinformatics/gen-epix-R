#' Client of the SeqDB application
#'
#' @description
#' Client of the SeqDB service. It has the methods of [CommondbClient] and the
#' SeqDB methods. Use `create_client("seqdb")` to create a configured client.
#' @export
SeqdbClient <- R6::R6Class(
    "SeqdbClient",
    inherit = CommondbClient,
    public = list(
        #' @description Create a client; the arguments are those of [BaseClient].
        #' @param ... Arguments of [CommondbClient].
        initialize = function(...) {
            super$initialize(...)
            private$crud_routes <- CRUD_ROUTES$seqdb
        },

        calculate_phylogenetic_tree = function(cmd) {
            body <- request_fields(
                cmd, "CalculatePhylogeneticTreeCommand",
                c(
                    "protocol_id", "tree_algorithm", "seq_profile_ids", "leaf_names",
                    "allowed_qc_results"
                )
            )
            response <- private$send_command(cmd, "POST", "/calculate/phylogenetic_tree", body)
            if (length(response) == 0L) {
                return(NULL)
            }
            decode_object(seqdb_model$PhylogeneticTree, response)
        },

        convert_seq_format = function(cmd) {
            body <- request_fields(
                cmd, "ConvertSeqFormatCommand",
                c("seq_ids", "from_format", "to_format", "to_ref_seq_id")
            )
            response <- private$send_command(cmd, "POST", "/convert/seq_format", body)
            as.character(unlist(response, use.names = FALSE))
        },

        retrieve_genetic_sequence_fasta_by_id = function(cmd, on_chunk = NULL) {
            body <- request_fields(cmd, "RetrieveSeqFastaCommand", c("seq_ids", "wrap"))
            body$file_name <- "dummy.fasta"
            private$send_stream(
                class(cmd)[[1L]], "POST", "/retrieve/seq_fasta",
                body = body, on_chunk = on_chunk
            )
        },

        create_file = function(cmd) {
            fields <- request_fields(
                cmd, "CreateFileCommand", c("format", "compression"), raw = "file"
            )
            body <- c(list(content = openssl::base64_encode(cmd$file$content)), fields)
            private$send_command(cmd, "POST", "/create/file", body)
        },

        retrieve_seq_distances_by_seq_profiles = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveSeqDistancesBySeqProfilesCommand",
                c(
                    "filter_other_seq_profiles", "seq_profile_ids", "protocol_id",
                    "allowed_qc_results"
                )
            )
            response <- private$send_command(
                cmd, "POST", "/retrieve/seq_distances_by_seq_profiles", body
            )
            decode_many(seqdb_model$FilteredSeqDistance, response)
        },

        retrieve_similar_profiles = function(cmd) {
            body <- request_fields(
                cmd, "RetrieveSimilarProfilesCommand",
                c("protocol_id", "profile_ids", "max_distance")
            )
            response <- private$send_command(cmd, "POST", "/retrieve/similar_profiles", body)
            as.character(unlist(response, use.names = FALSE))
        },

        retrieve_samples_by_id = function(cmd) {
            body <- request_fields(cmd, "RetrieveSamplesByIdCommand", "sample_ids")
            response <- private$send_command(cmd, "POST", "/retrieve/samples_by_ids", body)
            decode_many(seqdb_model$FullSample, response)
        },

        retrieve_sample_identifiers_by_id = function(cmd) {
            body <- request_fields(cmd, "RetrieveSampleIdentifiersByIdCommand", "sample_ids")
            response <- private$send_command(
                cmd, "POST", "/retrieve/sample_identifiers_by_ids", body
            )
            decode_many(seqdb_model$SampleIdentifier, response)
        },

        add_sample_traces = function(cmd) {
            body <- request_fields(cmd, "AddSampleTracesCommand", "traces")
            response <- private$send_command(cmd, "POST", "/add/sample_traces", body)
            decode_object(seqdb_model$TraceUpdateResult, response)
        },

        retrieve_samples_by_query = function(cmd) {
            fields <- request_fields(cmd, "RetrieveSamplesByQueryCommand", "sample_query")
            response <- private$send_command(
                cmd, "POST", "/retrieve/sample_ids_by_query", fields$sample_query
            )
            decode_object(seqdb_model$SampleQueryResult, response)
        },

        update_seq_distances = function(cmd) {
            response <- private$send_whole_command(
                cmd, "UpdateSeqDistancesCommand", "/update/seq_distances"
            )
            decode_many(seqdb_model$CalculateSeqDistancesEtlResult, response)
        },

        retrieve_seq_distance_protocol_ids = function() {
            protocols <- self$crud(
                seqdb_command$ProtocolCrudCommand$new(operation = "READ_ALL")
            )
            is_distance <- function(protocol) identical(protocol$protocol_type, "SEQ_DISTANCE")
            vapply(Filter(is_distance, protocols), function(x) x$id, character(1))
        },

        upload_samples = function(cmd) {
            response <- private$send_whole_command(
                cmd, "UploadSamplesCommand", "/upload/samples"
            )
            decode_object(seqdb_model$SampleBatchUploadResult, response)
        },

        retrieve_best_seq_per_sample = function(cmd) {
            named_values(private$send_whole_command(
                cmd, "RetrieveBestSeqPerSampleCommand", "/retrieve/best_seq_per_sample"
            ))
        },

        retrieve_best_seq_profile_per_sample = function(cmd) {
            named_values(private$send_whole_command(
                cmd, "RetrieveBestSeqProfilePerSampleCommand",
                "/retrieve/best_seq_profile_per_sample"
            ))
        },

        retrieve_best_seq_classification_per_sample = function(cmd) {
            named_values(private$send_whole_command(
                cmd, "RetrieveBestSeqClassificationPerSampleCommand",
                "/retrieve/best_seq_classification_per_sample"
            ))
        },

        retrieve_seq_distance_last_modified = function(cmd) {
            fields <- request_fields(
                cmd, "RetrieveSeqDistanceLastModifiedCommand", "protocol_id"
            )
            path <- paste0(
                "/retrieve/seq_distance_last_modified/", path_segment(fields$protocol_id)
            )
            response <- private$send_command(cmd, "POST", path)
            if (length(response) == 0L) NULL else parse_datetime(response, "last_modified")
        }
    )
)
