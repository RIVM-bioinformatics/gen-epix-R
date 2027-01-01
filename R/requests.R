# Shared helpers of the client methods.

path_segment <- function(value) utils::URLencode(as.character(value), reserved = TRUE)

decode_many <- function(model, data) lapply(data, decode_object, generator = model)

# A JSON object of boolean values as a named logical vector.
named_logical <- function(data) {
    if (length(data) == 0L) structure(logical(), names = character()) else unlist(data)
}

# A JSON object of texts as a named character vector.
named_values <- function(data) {
    if (length(data) == 0L) structure(character(), names = character()) else unlist(data)
}

is_default_value <- function(value, spec) {
    if (is.null(value)) {
        return(TRUE)
    }
    default <- spec$default
    if (is.list(default) && identical(default$factory, "empty")) {
        return(length(value) == 0L)
    }
    if (is.null(default) || is.list(default)) {
        return(FALSE)
    }
    identical(value, coerce_value(default, spec$type, "default"))
}

# The fields of a command that have a value but are not part of the request.
unsent_fields <- function(cmd, sent) {
    specs <- class_by_name(cmd$class_id())$field_specs
    names <- setdiff(names(specs), c(sent, "id", "created_at"))
    Filter(function(name) !is_default_value(cmd[[name]], specs[[name]]), names)
}

# Check a command and return the fields that the request sends, in wire form.
# The request takes `raw` fields from the command itself, not in wire form.
request_fields <- function(cmd, classname, sent = character(), raw = character()) {
    if (!inherits(cmd, "GenepixModel") || !inherits(cmd, classname)) {
        stop("cmd must be a ", classname, ".", call. = FALSE)
    }
    extra <- unsent_fields(cmd, c(sent, raw))
    if (length(extra) > 0L) {
        stop(
            classname, ": the API does not receive ", paste(extra, collapse = ", "),
            ". Leave these fields at their default.",
            call. = FALSE
        )
    }
    cmd$to_wire(sent)
}
