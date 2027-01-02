#' Test for a single non-empty string.
#'
#' @param value Value to test.
#' @return `TRUE` or `FALSE`.
#' @noRd
is_single_string <- function(value) {
    is.character(value) && length(value) == 1L && !is.na(value) && nzchar(value)
}

or_else <- function(value, default) {
    if (is.null(value)) default else value
}
