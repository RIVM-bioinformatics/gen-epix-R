# Methods of the SeqDB models, by Python class.

MLVA_NO_LOCUS_REPEAT_NUMBER <- -1L
SEQ_CATEGORY_NAMESPACE <- "10cf7b44-957d-42fe-8620-7ba6b3ee4c0d"
PROTOCOL_NAMESPACE <- "d77819e2-1cdd-499d-b268-41fd06ecbc5a"
QC_RESULTS <- c("PENDING", "FAIL", "WARN", "PASS")

# Fields that a protocol type requires and permits.
PROTOCOL_TYPE_FIELDS <- list(
    ref_seq_id = list(
        required = character(),
        optional = c("ASSEMBLY", "SEQ_CLASSIFICATION", "SEQ_DISTANCE", "SEQ_PROFILE")
    ),
    seq_category_set_id = list(required = "SEQ_CLASSIFICATION", optional = character()),
    locus_set_id = list(
        required = character(),
        optional = c("PCR_MEASUREMENT", "SEQ_CLASSIFICATION", "SEQ_DISTANCE", "SEQ_PROFILE")
    ),
    seq_profile_type = list(required = "SEQ_PROFILE", optional = character()),
    seq_distance_type = list(required = "SEQ_DISTANCE", optional = character())
)
SET_FIELD_PROFILE_TYPES <- list(
    locus_set_id = c("ALLELE", "LOCUS", "MLVA"),
    ref_seq_id = "SNP"
)
DISTANCE_PROFILE_TYPES <- c(
    ALLELE_HAMMING = "ALLELE", SNP_HAMMING = "SNP", KMER_EUCLIDEAN = "KMER",
    MLVA_EUCLIDEAN = "MLVA", MLVA_HAMMING = "MLVA"
)
SET_CODE_FIELDS <- c(
    locus_set_id = "locus_set_code",
    seq_category_set_id = "seq_category_set_code",
    ref_seq_id = "ref_seq_code"
)

REF_BASED_FORMATS <- c("DNA_COMPACT_REF_BASED_B64", "JDNA_REF_BASED_B64")

unsupported_codec <- function(format) {
    stop("The sequence format ", format, " is not supported in R.", call. = FALSE)
}

distance_profile_type <- function(seq_distance_type) {
    profile_type <- if (!is.null(seq_distance_type)) {
        DISTANCE_PROFILE_TYPES[seq_distance_type]
    }
    if (is.null(profile_type) || is.na(profile_type)) {
        stop(
            "Unable to determine SeqProfileType for SeqDistanceType ",
            or_else(seq_distance_type, "NULL"),
            call. = FALSE
        )
    }
    unname(profile_type)
}

check_protocol_fields <- function(protocol_type, values) {
    for (field in names(PROTOCOL_TYPE_FIELDS)) {
        rule <- PROTOCOL_TYPE_FIELDS[[field]]
        if (protocol_type %in% rule$required) {
            if (is.null(values[[field]])) {
                stop(field, " must be filled for ", protocol_type, " protocols.", call. = FALSE)
            }
        } else if (!protocol_type %in% rule$optional && !is.null(values[[field]])) {
            stop(field, " must be empty for non-", protocol_type, " protocols.", call. = FALSE)
        }
    }
    profile_type <- switch(protocol_type,
        SEQ_PROFILE = values$seq_profile_type,
        SEQ_DISTANCE = distance_profile_type(values$seq_distance_type)
    )
    if (is.null(profile_type)) {
        return(invisible(NULL))
    }
    for (field in names(SET_FIELD_PROFILE_TYPES)) {
        used <- profile_type %in% SET_FIELD_PROFILE_TYPES[[field]]
        if (used && is.null(values[[field]])) {
            stop(field, " must be filled for ", profile_type, " profiles.", call. = FALSE)
        }
        if (!used && !is.null(values[[field]])) {
            stop(field, " must be empty for ", profile_type, " profiles.", call. = FALSE)
        }
    }
}

# The value of an enumeration in the derived protocol name, as Python writes it.
enum_code_text <- function(field, value) {
    if (is.null(value)) {
        return("None")
    }
    type <- seqdb_Protocol$field_specs[[field]]$type
    code <- type$codes[match(value, type$values)]
    if (is.na(code)) {
        stop("Unknown value of ", field, ": ", value, call. = FALSE)
    }
    as.character(code)
}

# Fields of a model that another model class also has, without NULL values.
shared_fields <- function(object, generator) {
    names <- intersect(
        names(generator$field_specs), names(class_by_name(object$class_id())$field_specs)
    )
    values <- stats::setNames(lapply(names, function(name) object[[name]]), names)
    values[!vapply(values, is.null, logical(1))]
}

contig_lengths <- function(seq) vapply(seq$contigs, function(x) as.numeric(x$length), numeric(1))

# Comma-separated positions or inclusive ranges, as start and end pairs.
position_ranges <- function(text) {
    if (is.null(text) || !nzchar(text)) {
        return(list())
    }
    lapply(strsplit(text, ",", fixed = TRUE)[[1L]], function(range) {
        bounds <- as.integer(strsplit(range, "-", fixed = TRUE)[[1L]])
        c(bounds[[1L]], bounds[[length(bounds)]])
    })
}

comma_parts <- function(text) {
    if (is.null(text) || !nzchar(text)) {
        return(character())
    }
    strsplit(text, ",", fixed = TRUE)[[1L]]
}

# Ranges that start with a symbol and a separator, such as "R:5-7".
symbol_ranges <- function(text) {
    lapply(comma_parts(text), function(part) {
        list(symbol = tolower(substr(part, 1L, 1L)), range = position_ranges(substring(part, 3L))[[1L]])
    })
}

nextclade_snps <- function(nextclade) {
    substitutions <- comma_parts(nextclade$substitutions)
    substitutions <- substitutions[nzchar(substitutions)]
    positions <- as.integer(substring(substitutions, 2L, nchar(substitutions) - 1L))
    nucleotides <- tolower(substring(substitutions, nchar(substitutions)))
    for (item in symbol_ranges(nextclade$non_acgtns)) {
        values <- seq.int(item$range[[1L]], item$range[[2L]])
        positions <- c(positions, values)
        nucleotides <- c(nucleotides, rep(item$symbol, length(values)))
    }
    order <- order(positions, method = "radix")
    data.frame(position = positions[order], nucleotide = nucleotides[order])
}

# The 16-byte allele IDs of an ordered allele profile, as rows of a raw matrix.
allele_matrix <- function(profile) {
    if (profile$format != "ORDERED_ALLELE_IDS") {
        stop("Unable to parse allele IDs for this allele profile format", call. = FALSE)
    }
    bytes <- jsonlite::base64_dec(profile$content)
    matrix(bytes, ncol = 16L, byrow = TRUE)
}

is_null_allele <- function(bytes) all(bytes == as.raw(0L))

check_allele_profile <- function(profile, message) {
    if (profile$seq_profile_type != "ALLELE") {
        stop(message, call. = FALSE)
    }
}

QualityMixin_static <- list(
    get_sort_key = function(instance) {
        c(match(instance$qc_result, QC_RESULTS), or_else(instance$qc_score, -Inf))
    }
)

QualityMixin_active <- list(
    qc_result = function(value) {
        if (!missing(value)) read_only()
        if (self$qc_result_human == "PENDING") self$qc_result_machine else self$qc_result_human
    }
)

BaseSeq_static <- list(
    get_seq_hash = function(seq) sha256_uuid(charToRaw(enc2utf8(seq)))
)

BaseSeq_methods <- list(
    get_nucleotide_seq = function(ref_seq_str = NULL) {
        format <- self$seq_format
        if (format == "HASH_ONLY") {
            stop("Cannot retrieve nucleotide sequence for HASH_ONLY format", call. = FALSE)
        }
        if (format %in% c("STR_DNA", "STR_DNA_INCL_GAP")) {
            return(self$seq)
        }
        if (format %in% c("STR_DNA_GZB64", "STR_DNA_INCL_GAP_GZB64")) {
            frame <- jsonlite::base64_dec(self$seq)
            return(rawToChar(memDecompress(frame, type = "gzip")))
        }
        if (format == "DNA_COMPACT_B64") {
            unsupported_codec(format)
        }
        if (is.null(ref_seq_str)) {
            stop("Reference sequence string must be provided", call. = FALSE)
        }
        unsupported_codec(format)
    },
    get_ref_seq_id = function() {
        if (self$seq_format %in% REF_BASED_FORMATS) {
            unsupported_codec(self$seq_format)
        }
        NULL
    }
)

SeqCategory_static <- list(
    derive_id = function(seq_category_set_code, code) {
        uuid5(SEQ_CATEGORY_NAMESPACE, paste0(seq_category_set_code, ".", code))
    }
)

SeqDistance_methods <- list(
    get_profile_distance_map = function() {
        if (self$format != "PROFILE_DISTANCE_MAP") {
            stop("Unsupported format: ", self$format, call. = FALSE)
        }
        distances <- jsonlite::fromJSON(self$content, simplifyVector = FALSE)
        stats::setNames(as.numeric(unlist(distances)), names(distances))
    }
)

LocusSet_active <- list(
    n_loci = function(value) {
        if (!missing(value)) read_only()
        length(self$locus_ids)
    }
)

ReadSet_active <- list(
    is_available = function(value) {
        if (!missing(value)) read_only()
        !is.null(self$fwd_uri) || !is.null(self$fwd_file_id) ||
            !is.null(self$rev_uri) || !is.null(self$rev_file_id)
    }
)

Seq_active <- list(
    is_available = function(value) {
        if (!missing(value)) read_only()
        length(self$contigs) > 0L
    },
    n_contigs = function(value) {
        if (!missing(value)) read_only()
        length(self$contigs)
    },
    length = function(value) {
        if (!missing(value)) read_only()
        sum(contig_lengths(self))
    },
    max_contig_length = function(value) {
        if (!missing(value)) read_only()
        max(0, contig_lengths(self))
    },
    min_contig_length = function(value) {
        if (!missing(value)) read_only()
        if (length(self$contigs) == 0L) 0 else min(contig_lengths(self))
    },
    median_contig_length = function(value) {
        if (!missing(value)) read_only()
        if (length(self$contigs) == 0L) 0 else stats::median(contig_lengths(self))
    },
    n50 = function(value) {
        if (!missing(value)) read_only()
        lengths <- sort(contig_lengths(self), decreasing = TRUE)
        if (length(lengths) == 0L) {
            return(0)
        }
        lengths[[which(cumsum(lengths) >= sum(lengths) / 2)[[1L]]]]
    }
)

Seq_methods <- list(
    get_ref_seq_ids = function() {
        ids <- lapply(self$contigs, function(contig) contig$get_ref_seq_id())
        unique(as.character(unlist(ids)))
    }
)

# The inclusive positions from start to end, which must be in the sequence.
sequence_positions <- function(seq, start, end) {
    positions <- seq_len(max(0L, end - start + 1L)) + start - 1L
    if (any(positions > length(seq))) {
        stop(
            "Position ", max(positions), " is outside the reference sequence of length ",
            length(seq), ".",
            call. = FALSE
        )
    }
    positions
}

Seq_static <- list(
    get_nucleotide_seq_from_nextclade_format = function(ref_seq, nextclade_dict) {
        seq <- strsplit(ref_seq, "")[[1L]]
        for (substitution in comma_parts(nextclade_dict$substitutions)) {
            size <- nchar(substitution)
            reference <- tolower(substr(substitution, 1L, 1L))
            position <- as.integer(substr(substitution, 2L, size - 1L))
            if (!identical(seq[[position]], reference)) {
                stop(
                    "Provided reference sequence does not match with reference positions ",
                    "encoded in substitutions at position ", position, ": ",
                    toupper(seq[[position]]), " provided, found ", toupper(reference),
                    call. = FALSE
                )
            }
            seq[[position]] <- tolower(substring(substitution, size))
        }
        for (item in symbol_ranges(nextclade_dict$non_acgtns)) {
            seq[sequence_positions(seq, item$range[[1L]], item$range[[2L]])] <- item$symbol
        }
        for (range in position_ranges(nextclade_dict$missings)) {
            seq[sequence_positions(seq, range[[1L]], range[[2L]])] <- "n"
        }
        for (range in position_ranges(nextclade_dict$deletions)) {
            seq[sequence_positions(seq, range[[1L]], range[[2L]])] <- ""
        }
        for (insertion in comma_parts(nextclade_dict$insertions)) {
            parts <- strsplit(insertion, ":", fixed = TRUE)[[1L]]
            position <- as.integer(parts[[1L]])
            seq[[position]] <- paste0(seq[[position]], tolower(parts[[2L]]))
        }
        start <- nextclade_dict$alignment_start
        if (!is.null(start) && as.integer(start) > 1L) {
            seq[sequence_positions(seq, 1L, as.integer(start) - 1L)] <- ""
        }
        end <- nextclade_dict$alignment_end
        if (!is.null(end) && as.integer(end) < length(seq)) {
            seq[seq.int(as.integer(end) + 1L, length(seq))] <- ""
        }
        paste(seq, collapse = "")
    }
)

Protocol_static <- list(
    derive_id = function(git_commit_hash, protocol_type, seq_profile_type = NULL,
                         seq_distance_type = NULL, ref_seq_id = NULL,
                         locus_set_id = NULL, seq_category_set_id = NULL) {
        if (is.null(git_commit_hash)) {
            stop("git_commit_hash must be filled to derive a protocol id.", call. = FALSE)
        }
        check_protocol_fields(protocol_type, list(
            ref_seq_id = ref_seq_id, seq_category_set_id = seq_category_set_id,
            locus_set_id = locus_set_id, seq_profile_type = seq_profile_type,
            seq_distance_type = seq_distance_type
        ))
        id_text <- function(value) if (is.null(value)) "None" else normalize_uuid(value)
        name <- paste(
            git_commit_hash,
            enum_code_text("protocol_type", protocol_type),
            id_text(ref_seq_id),
            id_text(seq_category_set_id),
            id_text(locus_set_id),
            enum_code_text("seq_profile_type", seq_profile_type),
            enum_code_text("seq_distance_type", seq_distance_type),
            sep = "."
        )
        uuid5(PROTOCOL_NAMESPACE, name)
    },
    get_set_field = function(protocol_type, seq_profile_type) {
        if (protocol_type == "SEQ_CLASSIFICATION") {
            return("seq_category_set_id")
        }
        if (protocol_type == "SEQ_PROFILE" && !is.null(seq_profile_type)) {
            for (field in names(SET_FIELD_PROFILE_TYPES)) {
                if (seq_profile_type %in% SET_FIELD_PROFILE_TYPES[[field]]) {
                    return(field)
                }
            }
        }
        NULL
    }
)

Protocol_methods <- list(
    get_seq_profile_type_for_distance_protocol = function() {
        if (self$protocol_type != "SEQ_DISTANCE") {
            stop(
                "Protocol type ", self$protocol_type, " is not a sequence distance ",
                "protocol, cannot determine SeqProfileType.",
                call. = FALSE
            )
        }
        distance_profile_type(self$seq_distance_type)
    }
)

ProtocolForUpload_methods <- list(
    get_derived_id = function() {
        seqdb_Protocol$derive_id(
            self$git_commit_hash, self$protocol_type,
            ref_seq_id = self$ref_seq_id,
            seq_category_set_id = self$seq_category_set_id,
            locus_set_id = self$locus_set_id,
            seq_profile_type = self$seq_profile_type,
            seq_distance_type = self$seq_distance_type
        )
    },
    to_protocol = function() {
        unresolved <- vapply(names(SET_CODE_FIELDS), function(field) {
            identical(self[[field]], NULL_ID) && !is.null(self[[SET_CODE_FIELDS[[field]]]])
        }, logical(1))
        if (any(unresolved)) {
            stop("Set ids must be resolved before converting a protocol for upload.", call. = FALSE)
        }
        derived_id <- self$get_derived_id()
        if (!self$id %in% c(NULL_ID, derived_id)) {
            stop(
                "Protocol id ", self$id, " must equal ", derived_id,
                ", derived from its identity fields.",
                call. = FALSE
            )
        }
        data <- shared_fields(self, seqdb_Protocol)
        data$id <- derived_id
        do.call(seqdb_Protocol$new, data, quote = TRUE)
    }
)

SeqCategoryForUpload_methods <- list(
    to_seq_category = function() {
        code <- self$seq_category_set_code
        if (identical(self$seq_category_set_id, NULL_ID) || is.null(code) || !nzchar(code)) {
            stop(
                "The set id and code must be resolved before converting a category for upload.",
                call. = FALSE
            )
        }
        derived_id <- seqdb_SeqCategory$derive_id(code, self$code)
        if (!self$id %in% c(NULL_ID, derived_id)) {
            stop(
                "Category id ", self$id, " must equal ", derived_id,
                ", derived from its set code and code.",
                call. = FALSE
            )
        }
        data <- shared_fields(self, seqdb_SeqCategory)
        data$id <- derived_id
        data$seq_category_set <- NULL
        do.call(seqdb_SeqCategory$new, data, quote = TRUE)
    }
)

SeqProfile_methods <- list(
    get_aligned_nucleotide_seq = function(ref_seq = NULL) {
        if (self$seq_profile_type != "SNP") {
            stop("Aligned nucleotide sequence can only be retrieved for SNP profiles", call. = FALSE)
        }
        self$content
    },
    get_allele_array = function() {
        check_allele_profile(self, "Allele array can only be computed for allele profiles")
        allele_matrix(self)
    },
    get_allele_id_bytes = function() {
        check_allele_profile(self, "Allele IDs can only be retrieved for allele profiles")
        rows <- allele_matrix(self)
        lapply(seq_len(nrow(rows)), function(i) {
            if (!is_null_allele(rows[i, ])) rows[i, ]
        })
    },
    get_allele_ids = function() {
        check_allele_profile(self, "Allele IDs can only be retrieved for allele profiles")
        rows <- allele_matrix(self)
        vapply(seq_len(nrow(rows)), function(i) {
            if (is_null_allele(rows[i, ])) NA_character_ else bytes_uuid(rows[i, ])
        }, character(1))
    },
    get_kmer_frequency_map = function() {
        if (self$format != "KMER_FREQUENCY_MAP") {
            stop("Unable to parse k-mer frequency map for this k-mer profile format", call. = FALSE)
        }
        values <- jsonlite::fromJSON(self$content, simplifyVector = FALSE)
        stats::setNames(as.numeric(unlist(values)), names(values))
    },
    get_missing_seq_ranges = function(ref_seq_length) {
        if (self$format != "NEXTCLADE") {
            stop("Unable to parse missing sequence ranges for format ", self$format, call. = FALSE)
        }
        nextclade <- jsonlite::fromJSON(self$content, simplifyVector = FALSE)
        start <- as.integer(nextclade$alignment_start)
        end <- as.integer(nextclade$alignment_end)
        ranges <- c(
            if (start > 1L) list(c(1L, start - 1L)),
            if (end < ref_seq_length) list(c(end + 1L, as.integer(ref_seq_length))),
            position_ranges(nextclade$missings)
        )
        starts <- vapply(ranges, `[[`, integer(1), 1L)
        order <- order(starts, method = "radix")
        data.frame(start = starts[order], end = vapply(ranges, `[[`, integer(1), 2L)[order])
    },
    get_n_loci = function() {
        check_allele_profile(self, "Number of loci can only be retrieved for allele profiles")
        rows <- allele_matrix(self)
        sum(!vapply(seq_len(nrow(rows)), function(i) is_null_allele(rows[i, ]), logical(1)))
    },
    get_repeat_numbers = function() {
        if (self$format != "ORDERED_REPEAT_NUMBERS") {
            stop("Unable to parse repeat numbers for this MLVA profile format", call. = FALSE)
        }
        as.integer(unlist(jsonlite::fromJSON(self$content, simplifyVector = FALSE)))
    },
    get_snps = function() {
        if (self$format != "NEXTCLADE") {
            stop("Unable to parse SNPs for SNP profile format ", self$format, call. = FALSE)
        }
        nextclade_snps(jsonlite::fromJSON(self$content, simplifyVector = FALSE))
    }
)

# A list of allele IDs, with NULL or NA for a missing locus.
allele_id_bytes <- function(allele_ids) {
    unlist(lapply(allele_ids, function(id) {
        if (is_missing_value(id)) uuid_bytes(NULL_ID) else uuid_bytes(id)
    }))
}

SeqProfile_static <- list(
    get_allele_profile_hash = function(allele_ids) {
        sha256_uuid(or_else(allele_id_bytes(allele_ids), raw()))
    },
    get_kmer_profile_hash = function(kmer_frequency_map) {
        bytes <- lapply(code_point_sort(names(kmer_frequency_map)), function(kmer) {
            frequency <- as.numeric(kmer_frequency_map[[kmer]])
            c(charToRaw(kmer), writeBin(frequency, raw(), size = 8L, endian = "big"))
        })
        sha256_uuid(or_else(unlist(bytes), raw()))
    },
    get_mlva_profile_hash = function(repeat_numbers) {
        bytes <- lapply(repeat_numbers, function(number) {
            if (is_missing_value(number)) number <- MLVA_NO_LOCUS_REPEAT_NUMBER
            writeBin(as.integer(number), raw(), size = 4L, endian = "big")
        })
        sha256_uuid(or_else(unlist(bytes), raw()))
    },
    get_ordered_allele_ids_representation = function(allele_ids) {
        jsonlite::base64_enc(or_else(allele_id_bytes(allele_ids), raw()))
    },
    get_ordered_repeat_numbers_representation = function(repeat_numbers) {
        values <- vapply(repeat_numbers, function(number) {
            if (is_missing_value(number)) MLVA_NO_LOCUS_REPEAT_NUMBER else as.integer(number)
        }, integer(1))
        paste0("[", paste(values, collapse = ", "), "]")
    },
    get_snp_profile_hash = function(snps) {
        # `snps` is a data frame of get_snps() or a list of position and nucleotide pairs.
        if (is.data.frame(snps)) {
            positions <- snps$position
            nucleotides <- snps$nucleotide
        } else {
            positions <- vapply(snps, function(x) as.integer(x[[1L]]), integer(1))
            nucleotides <- vapply(snps, function(x) as.character(x[[2L]]), character(1))
        }
        order <- order(positions, method = "radix")
        text <- paste0(positions[order], nucleotides[order], collapse = "")
        sha256_uuid(charToRaw(text))
    }
)

# Every child of every sample; all of them refer to a protocol.
children_with_protocol <- function(batch) {
    fields <- seqdb_SampleForUpload$constants$CHILD_FIELD_NAMES
    unlist(
        lapply(batch$samples, function(sample) {
            unlist(lapply(fields, function(field) sample[[field]]), recursive = FALSE)
        }),
        recursive = FALSE
    )
}

unique_texts <- function(values) unique(as.character(unlist(values)))

SampleBatchForUpload_methods <- list(
    get_missing_allele_ids = function() {
        present <- unique_texts(lapply(self$alleles, function(x) x$id))
        setdiff(self$get_referenced_allele_ids(), present)
    },
    get_referenced_allele_ids = function() {
        referenced <- character()
        for (sample in self$samples) {
            for (profile in sample$seq_profiles) {
                if (profile$seq_profile_type != "ALLELE") next
                if (!is.null(profile$locus_allele_id_map)) {
                    values <- unname(profile$locus_allele_id_map)
                } else if (!is.null(profile$allele_ids)) {
                    values <- profile$allele_ids
                } else if (nzchar(profile$content)) {
                    values <- profile$get_allele_ids()
                } else {
                    stop(
                        "Unable to determine referenced allele ids: profile carries none ",
                        "of the known allele representations.",
                        call. = FALSE
                    )
                }
                values <- as.character(unlist(values))
                referenced <- c(referenced, values[!is.na(values) & values != NULL_ID])
            }
        }
        unique(referenced)
    },
    get_referenced_protocol_codes = function() {
        codes <- unique_texts(lapply(children_with_protocol(self), function(x) x$protocol_code))
        codes[nzchar(codes)]
    },
    get_referenced_protocol_ids = function() {
        ids <- unique_texts(lapply(children_with_protocol(self), function(x) x$protocol_id))
        ids[ids != NULL_ID]
    },
    get_referenced_seq_category_keys = function() {
        classifications <- unlist(
            lapply(self$samples, function(x) x$seq_classifications),
            recursive = FALSE
        )
        ids <- unique_texts(lapply(classifications, function(x) x$primary_category_id))
        codes <- unique_texts(lapply(classifications, function(x) x$primary_category_code))
        list(ids = ids[ids != NULL_ID], codes = codes[nzchar(codes)])
    },
    get_unreferenced_protocols = function() {
        ids <- self$get_referenced_protocol_ids()
        codes <- self$get_referenced_protocol_codes()
        Filter(function(x) !x$id %in% ids && !x$code %in% codes, as.list(self$protocols))
    },
    get_unreferenced_seq_categories = function() {
        keys <- self$get_referenced_seq_category_keys()
        Filter(
            function(x) !x$code %in% keys$codes && (x$id == NULL_ID || !x$id %in% keys$ids),
            as.list(self$seq_categories)
        )
    },
    trim_alleles = function(also_exclude = NULL) {
        if (length(self$alleles) == 0L) {
            return(invisible(NULL))
        }
        referenced <- self$get_referenced_allele_ids()
        trimmed <- Filter(
            function(x) x$id %in% referenced && !x$id %in% also_exclude,
            self$alleles
        )
        self$alleles <- if (length(trimmed) > 0L) trimmed
        invisible(NULL)
    },
    trim_protocols = function() {
        if (length(self$protocols) == 0L) {
            return(invisible(NULL))
        }
        unreferenced <- self$get_unreferenced_protocols()
        ids <- unique_texts(lapply(unreferenced, function(x) x$id))
        ids <- ids[ids != NULL_ID]
        codes <- unique_texts(lapply(unreferenced, function(x) x$code))
        kept <- Filter(function(x) !x$id %in% ids && !x$code %in% codes, self$protocols)
        self$protocols <- if (length(kept) > 0L) kept
        invisible(NULL)
    },
    trim_seq_categories = function() {
        if (length(self$seq_categories) == 0L) {
            return(invisible(NULL))
        }
        codes <- unique_texts(lapply(self$get_unreferenced_seq_categories(), function(x) x$code))
        kept <- Filter(function(x) !x$code %in% codes, self$seq_categories)
        self$seq_categories <- if (length(kept) > 0L) kept
        invisible(NULL)
    }
)

# The first item with each key, in the order of the keys.
first_by_key <- function(items, key) {
    if (length(items) == 0L) {
        return(list())
    }
    keys <- vapply(items, key, character(1))
    items[!duplicated(keys)]
}

SampleBatchForUpload_class_methods <- list(
    merge = function(cls, batches, id = NULL, created_at = NULL) {
        check_mergeable(cls, batches)
        gather <- function(field) {
            unlist(lapply(batches, function(batch) batch[[field]]), recursive = FALSE)
        }
        alleles_present <- any_of(batches, function(batch) !is.null(batch$alleles))
        alleles <- first_by_key(gather("alleles"), function(x) x$id)
        protocols <- first_by_key(gather("protocols"), function(x) {
            if (x$id != NULL_ID) x$id else paste0("code:", x$code)
        })
        categories <- first_by_key(gather("seq_categories"), function(x) x$code)
        seed <- batches[[1L]]$clone()
        seed$alleles <- if (alleles_present) alleles
        seed$protocols <- if (length(protocols) > 0L) protocols
        seed$seq_categories <- if (length(categories) > 0L) categories
        rebuild_with_parents(seed, all_parents(batches), id, created_at)
    }
)

SampleBatchForUpload_active <- list(
    has_read_sets = function(value) {
        if (!missing(value)) read_only()
        has_items(self$samples, "read_sets")
    },
    has_seqs = function(value) {
        if (!missing(value)) read_only()
        has_items(self$samples, "seqs")
    },
    has_seq_taxonomies = function(value) {
        if (!missing(value)) read_only()
        has_items(self$samples, "seq_taxonomies")
    },
    has_seq_classifications = function(value) {
        if (!missing(value)) read_only()
        has_items(self$samples, "seq_classifications")
    },
    has_seq_profiles = function(value) {
        if (!missing(value)) read_only()
        has_items(self$samples, "seq_profiles")
    },
    has_pcr_measurements = function(value) {
        if (!missing(value)) read_only()
        has_items(self$samples, "pcr_measurements")
    },
    has_ast_measurements = function(value) {
        if (!missing(value)) read_only()
        has_items(self$samples, "ast_measurements")
    }
)

SampleUploadResult_methods <- list(
    get_errors = function() {
        nested_errors(
            self, logs_with(self, "ERROR"),
            c(
                "identifiers", "read_sets", "seqs", "seq_taxonomies",
                "seq_classifications", "seq_profiles", "pcr_measurements",
                "ast_measurements"
            )
        )
    }
)
