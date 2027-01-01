# Helpers of the hand-written model members.

NULL_ID <- "00000000-0000-0000-0000-000000000000"

utc_now <- function() as.POSIXct(Sys.time(), tz = "UTC")

uuid_bytes <- function(id) {
    hex <- gsub("-", "", id)
    as.raw(strtoi(substring(hex, seq(1L, 31L, 2L), seq(2L, 32L, 2L)), 16L))
}

bytes_uuid <- function(bytes) {
    hex <- paste(format(bytes[1:16]), collapse = "")
    paste(
        substring(hex, c(1L, 9L, 13L, 17L, 21L), c(8L, 12L, 16L, 20L, 32L)),
        collapse = "-"
    )
}

normalize_uuid <- function(id) bytes_uuid(uuid_bytes(id))

# The first 128 bits of the SHA-256 hash, as a UUID.
sha256_uuid <- function(bytes) bytes_uuid(as.raw(openssl::sha256(bytes)))

# The name-based UUID version 5 of Python's uuid.uuid5().
uuid5 <- function(namespace, name) {
    hash <- as.raw(openssl::sha1(c(uuid_bytes(namespace), charToRaw(enc2utf8(name)))))[1:16]
    hash[[7L]] <- (hash[[7L]] & as.raw(0x0f)) | as.raw(0x50)
    hash[[9L]] <- (hash[[9L]] & as.raw(0x3f)) | as.raw(0x80)
    bytes_uuid(hash)
}

# Sort texts by code point, as Python does.
code_point_sort <- function(values) sort(as.character(values), method = "radix")

any_of <- function(items, predicate) any(vapply(items, predicate, logical(1)))

n_items <- function(items, field) sum(vapply(items, function(x) length(x[[field]]), integer(1)))

has_items <- function(items, field) any_of(items, function(x) length(x[[field]]) > 0L)

read_only <- function(value) {
    stop("A computed value is read-only.", call. = FALSE)
}
