#' Client of the commondb application
#'
#' @description
#' Encapsulates a remote app client for the commondb service with OAuth2/NONE
#' authentication. The CaseDB, SeqDB and OMOPDB clients inherit its methods.
#' Use [create_client()] to create a configured client.
#' @export
CommondbClient <- R6::R6Class(
    "CommondbClient",
    inherit = BaseClient,
    public = list(
        #' @description Create a client; the arguments are those of [BaseClient].
        #' @param ... Arguments of [BaseClient].
        #' @param default_route_prefix Path before each route.
        initialize = function(..., default_route_prefix = "/v1") {
            super$initialize(..., default_route_prefix = default_route_prefix)
            private$crud_routes <- CRUD_ROUTES$commondb
        },

        get_access_token = function() {
            authorization <- private$auth_headers()$Authorization
            if (is.null(authorization) || !startsWith(authorization, "Bearer ")) {
                stop_service_error("Client is not configured to retrieve an access token.")
            }
            substring(authorization, nchar("Bearer ") + 1L)
        },

        get_identity_providers = function(cmd) {
            request_fields(cmd, "GetIdentityProvidersCommand")
            response <- private$send_command(cmd, "GET", "/identity_providers")
            decode_many(commondb_model$IdentityProvider, response)
        },

        invite_user = function(cmd) {
            body <- request_fields(
                cmd, "InviteUserCommand",
                c("key", "description", "roles", "organization_id")
            )
            response <- private$send_command(cmd, "POST", "/invite_user", body)
            decode_object(commondb_model$UserInvitation, response)
        },

        retrieve_invite_user_constraints = function(cmd) {
            request_fields(cmd, "RetrieveInviteUserConstraintsCommand")
            response <- private$send_command(cmd, "GET", "/invite_user/constraints")
            decode_object(commondb_model$UserInvitationConstraints, response)
        },

        register_invited_user = function(cmd) {
            fields <- request_fields(cmd, "RegisterInvitedUserCommand", "token")
            path <- paste0("/user_registrations/", path_segment(fields$token))
            decode_object(commondb_model$User, private$send_command(cmd, "POST", path))
        },

        organization_set_organization_update_association = function(cmd) {
            private$update_association(
                cmd, "OrganizationSetOrganizationUpdateAssociationCommand",
                "/organization_sets", "/organizations", "organization_set_members",
                commondb_model$OrganizationSetMember
            )
        },

        data_collection_set_data_collection_update_association = function(cmd) {
            private$update_association(
                cmd, "DataCollectionSetDataCollectionUpdateAssociationCommand",
                "/data_collection_sets", "/data_collections", "data_collection_set_members",
                commondb_model$DataCollectionSetMember
            )
        },

        retrieve_own_permissions = function(cmd) {
            request_fields(cmd, "RetrieveOwnPermissionsCommand")
            response <- private$send_command(cmd, "GET", "/user_me/permissions")
            decode_many(commondb_model$Permission, response)
        },

        retrieve_own_user = function(cmd) {
            request_fields(cmd, "RetrieveOwnUserCommand")
            decode_object(commondb_model$User, private$send_command(cmd, "GET", "/user_me"))
        },

        anonymize_user = function(cmd) {
            fields <- request_fields(cmd, "AnonymizeUserCommand", "tgt_user_id")
            path <- paste0("/user/", path_segment(fields$tgt_user_id), "/anonymize")
            private$send_command(cmd, "POST", path)
            invisible(NULL)
        },

        update_user = function(cmd) {
            fields <- request_fields(
                cmd, "UpdateUserCommand",
                c("tgt_user_id", "is_active", "roles", "organization_id")
            )
            path <- paste0("/update_user/", path_segment(fields$tgt_user_id))
            response <- private$send_command(cmd, "PUT", path, fields[-1L])
            decode_object(commondb_model$User, response)
        },

        update_user_own_organization = function(cmd) {
            body <- request_fields(cmd, "UpdateUserOwnOrganizationCommand", "organization_id")
            response <- private$send_command(cmd, "PUT", "/update_user_own_organization", body)
            decode_object(commondb_model$User, response)
        },

        organization_identifier_issuer_link_update_association = function(cmd) {
            private$update_association(
                cmd, "OrganizationIdentifierIssuerLinkUpdateAssociationCommand",
                "/organizations", "/identifier_issuers",
                "organization_identifier_issuer_links",
                commondb_model$OrganizationIdentifierIssuerLink
            )
        },

        retrieve_organization_contacts = function(cmd) {
            body <- request_fields(cmd, "RetrieveOrganizationContactsCommand", "organization_id")
            response <- private$send_command(cmd, "POST", "/retrieve/organization_contacts", body)
            decode_object(commondb_model$OrganizationContacts, response)
        },

        retrieve_organization_admin_name_emails = function(cmd) {
            request_fields(cmd, "RetrieveOrganizationAdminNameEmailsCommand")
            response <- private$send_command(cmd, "GET", "/retrieve_organization_admin_name_emails")
            decode_many(commondb_model$UserNameEmail, response)
        },

        delete_all_operational_data = function(cmd) {
            request_fields(cmd, "DeleteAllOperationalDataCommand")
            response <- private$send_command(cmd, "DELETE", "/operational_data")
            decode_object(commondb_model$DeleteAllOperationalDataResult, response)
        },

        delete_all_ref_data = function(cmd) {
            request_fields(cmd, "DeleteAllRefDataCommand")
            response <- private$send_command(cmd, "DELETE", "/ref_data")
            decode_object(commondb_model$DeleteAllRefDataResult, response)
        },

        retrieve_feature_flags = function(cmd) {
            request_fields(cmd, "RetrieveFeatureFlagsCommand")
            response <- private$send_command(cmd, "GET", "/retrieve/feature_flags")
            named_logical(response$feature_flags)
        },

        retrieve_licenses = function(cmd) {
            request_fields(cmd, "RetrieveLicensesCommand")
            response <- private$send_command(cmd, "POST", "/retrieve/licenses")
            decode_many(commondb_model$PackageMetadata, response)
        },

        retrieve_outages = function(cmd) {
            request_fields(cmd, "RetrieveOutagesCommand")
            response <- private$send_command(cmd, "GET", "/retrieve/outages")
            decode_many(commondb_model$Outage, response)
        }
    ),
    private = list(
        # Python sends these commands as a whole, without the user.
        send_whole_command = function(cmd, classname, path) {
            fields <- names(class_by_name(cmd$class_id())$field_specs)
            body <- request_fields(cmd, classname, fields)
            private$send_command(cmd, "POST", path, body)
        },

        update_association = function(cmd, classname, route, suffix, member_key, model) {
            fields <- request_fields(cmd, classname, c("obj_id1", "association_objs"))
            if (is.null(fields$obj_id1)) {
                stop(classname, ": obj_id1 is required.", call. = FALSE)
            }
            path <- paste0(route, "/", path_segment(fields$obj_id1), suffix)
            body <- stats::setNames(list(fields$association_objs), member_key)
            decode_many(model, private$send_command(cmd, "PUT", path, body))
        }
    )
)
