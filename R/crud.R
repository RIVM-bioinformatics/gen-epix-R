# The HTTP request of a CRUD command. The routes are those of the generated
# catalog CRUD_ROUTES; every entity has the same operations.

CRUD_OPERATIONS <- c(
    "CREATE_ONE", "CREATE_SOME", "READ_ALL", "READ_SOME", "READ_ONE",
    "UPDATE_ONE", "UPDATE_SOME", "DELETE_ONE", "DELETE_SOME", "DELETE_ALL"
)

crud_ids <- function(value, one, fail) {
    values <- unlist(value, use.names = FALSE)
    valid <- (is.character(values) || is.numeric(values)) && !anyNA(values) &&
        all(nzchar(as.character(values)))
    if (one && !(valid && !is.list(value) && length(values) == 1L)) {
        fail("obj_ids must be one ID.")
    }
    if (!one && !(valid && length(values) > 0L)) {
        fail("obj_ids must contain one or more IDs.")
    }
    if (is.numeric(values)) format(values, scientific = FALSE, trim = TRUE) else values
}

crud_object <- function(value, model, fail) {
    if (inherits(value, "R6")) {
        if (!identical(value$class_id(), model$class_id)) {
            fail("objs must be objects of ", model$classname, ".")
        }
        return(value)
    }
    if (!is.list(value) || is.null(names(value))) {
        fail("objs must be a ", model$classname, " object or a named list of its fields.")
    }
    do.call(model$new, value, quote = TRUE)
}

crud_objects <- function(value, model, fail) {
    if (!is.list(value) || !is.null(names(value))) {
        fail("objs must be a list of ", model$classname, " objects.")
    }
    lapply(value, crud_object, model = model, fail = fail)
}

# Return the method, path, query and body of a CRUD command and a function that
# decodes the response.
build_crud_request <- function(cmd, route) {
    operation <- cmd$operation
    fail <- function(...) {
        stop(class(cmd)[[1L]], " ", operation, ": ", ..., call. = FALSE)
    }
    if (!operation %in% CRUD_OPERATIONS) {
        fail("the API does not expose this operation.")
    }
    # The routes receive no other fields. A DELETE_ALL route deletes every object,
    # so a command that asks for a filtered deletion must not reach it.
    sent <- c("operation", switch(operation,
        READ_ONE = , READ_SOME = , DELETE_ONE = , DELETE_SOME = "obj_ids",
        CREATE_ONE = , CREATE_SOME = , UPDATE_ONE = , UPDATE_SOME = "objs",
        READ_ALL = c("query_filter", "limit", "offset", if (!is.null(cmd$query_filter)) "return_id")
    ))
    extra <- unsent_fields(cmd, sent)
    if (length(extra) > 0L) {
        fail("the request does not use ", paste(extra, collapse = ", "), ".")
    }

    model <- cmd$MODEL_CLASS
    base <- route[["path"]]
    one <- function(data) decode_object(model, data)
    many <- function(data) decode_many(model, data)
    ids <- function(data) if (length(data) > 0L) unlist(data, use.names = FALSE) else character()
    request <- function(method, path, decode, body = NULL, query = list()) {
        list(method = method, path = path, body = body, query = query, decode = decode)
    }
    batch_ids <- function() {
        list(ids = as.character(jsonlite::toJSON(crud_ids(cmd$obj_ids, FALSE, fail))))
    }
    one_path <- function(id) paste0(base, "/", path_segment(id))
    wire <- function(objects) lapply(objects, function(object) object$to_wire())

    switch(operation,
        READ_ALL = {
            query <- list(
                limit = if (cmd$limit > 0L) cmd$limit,
                offset = if (cmd$offset > 0L) cmd$offset
            )
            if (is.null(cmd$query_filter)) {
                request("GET", base, many, query = query)
            } else {
                path <- paste0(base, if (cmd$return_id) "/query/ids" else "/query")
                decode <- if (cmd$return_id) ids else many
                request("POST", path, decode, cmd$query_filter$to_wire(), query)
            }
        },
        READ_ONE = request("GET", one_path(crud_ids(cmd$obj_ids, TRUE, fail)), one),
        READ_SOME = request("GET", paste0(base, "/batch"), many, query = batch_ids()),
        CREATE_ONE = request("POST", base, one, crud_object(cmd$objs, model, fail)$to_wire()),
        CREATE_SOME = request(
            "POST", paste0(base, "/batch"), many, wire(crud_objects(cmd$objs, model, fail))
        ),
        UPDATE_ONE = {
            object <- crud_object(cmd$objs, model, fail)
            id <- object[[route[["id_field"]]]]
            if (is.null(id)) {
                fail("objs must have a value for ", route[["id_field"]], ".")
            }
            request("PUT", one_path(id), one, object$to_wire())
        },
        UPDATE_SOME = request(
            "PUT", paste0(base, "/batch"), many, wire(crud_objects(cmd$objs, model, fail))
        ),
        DELETE_ONE = request("DELETE", one_path(crud_ids(cmd$obj_ids, TRUE, fail)), ids),
        DELETE_SOME = request("DELETE", paste0(base, "/batch"), ids, query = batch_ids()),
        DELETE_ALL = request("DELETE", base, function(data) NULL)
    )
}
