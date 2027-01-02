# Expected hashes, IDs and sequences come from the Python models.

test_that("sample batches refer to their reference data", {
    batch <- sample_batch()
    expect_true(batch$has_seq_profiles)
    expect_false(batch$has_seqs || batch$has_read_sets || batch$has_seq_taxonomies ||
        batch$has_seq_classifications || batch$has_pcr_measurements ||
        batch$has_ast_measurements)
    expect_equal(batch$get_referenced_allele_ids(), c(A, B))
    expect_equal(batch$get_missing_allele_ids(), character())
    expect_equal(batch$get_referenced_protocol_ids(), A)
    expect_equal(batch$get_referenced_protocol_codes(), character())
    expect_equal(batch$get_referenced_seq_category_keys(), list(ids = character(), codes = character()))
    expect_equal(batch$get_unreferenced_protocols()[[1L]]$code, "unused")
    expect_length(batch$get_unreferenced_seq_categories(), 1L)

    batch$trim_alleles(also_exclude = B)
    batch$trim_protocols()
    batch$trim_seq_categories()
    expect_length(batch$alleles, 1L)
    expect_length(batch$protocols, 1L)
    expect_null(batch$seq_categories)
    expect_length(seqdb_model$SampleUploadResult$new()$get_errors(), 0L)
})

test_that("sequences, hashes and derived IDs equal those of Python", {
    expect_equal(seqdb_model$Contig$get_seq_hash("acgt"), "48752e49-fec8-b5ae-2586-0bf7c4f4a0f0")
    profile <- seqdb_model$SeqProfile
    expect_equal(
        profile$get_allele_profile_hash(list(A, NULL)), "3269aeb6-8315-04cb-8679-ea40f7490729"
    )
    expect_equal(
        profile$get_ordered_allele_ids_representation(list(A, NULL)),
        "AAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAA="
    )
    expect_equal(
        profile$get_kmer_profile_hash(list(ac = 0.25, aa = 0.5)),
        "cfc1fdf7-7337-623c-1915-67713ff1d5c4"
    )
    expect_equal(
        profile$get_mlva_profile_hash(list(3L, NULL)), "a7a433f4-573f-250a-0d70-abad78d3f73a"
    )
    expect_equal(
        profile$get_snp_profile_hash(list(list(7L, "t"), list(2L, "g"))),
        "346e79de-2b45-072a-5f55-798a637a2810"
    )
    expect_equal(profile$get_ordered_repeat_numbers_representation(list(3L, NULL)), "[3, -1]")
    expect_equal(
        seqdb_model$SeqCategory$derive_id("set", "code"), "ad2e0b17-cb63-59da-9159-f45249c63b6c"
    )
    expect_equal(
        seqdb_model$Protocol$derive_id(
            "abc", "SEQ_DISTANCE", seq_distance_type = "SNP_HAMMING", ref_seq_id = A
        ),
        "dcbcde49-4b60-5e2f-bb15-a0e0813d3d3b"
    )
    expect_error(seqdb_model$Protocol$derive_id("abc", "SEQ_PROFILE"), "seq_profile_type")

    contig <- seqdb_model$Contig$new(seq = "H4sIAAAAAAAC/0tMTi/JAwAF3CLnBQAAAA==",
        seq_format = "STR_DNA_GZB64")
    expect_equal(contig$get_nucleotide_seq(), "acgtn")
    expect_null(contig$get_ref_seq_id())
    ref_based <- seqdb_model$Contig$new(seq = "x", seq_format = "JDNA_REF_BASED_B64")
    expect_error(ref_based$get_ref_seq_id(), "not supported in R")
    expect_error(ref_based$get_nucleotide_seq("acgt"), "not supported in R")
    expect_equal(
        seqdb_model$Seq$get_nucleotide_seq_from_nextclade_format("acgtacgtac", list(
            substitutions = "A1G", non_acgtns = "R:3-4", missings = "5", deletions = "6-7",
            insertions = "8:AC", alignment_start = 1L, alignment_end = 9L
        )),
        "gcrrntaca"
    )
})

test_that("NextClade positions must be inside the reference sequence", {
    convert <- function(nextclade) {
        seqdb_model$Seq$get_nucleotide_seq_from_nextclade_format("acgt", nextclade)
    }
    for (nextclade in list(
        list(non_acgtns = "R:4-5"), list(missings = "6"), list(deletions = "5"),
        list(alignment_start = 6L)
    )) {
        expect_error(convert(nextclade), "outside the reference", info = names(nextclade))
    }
    # These read the position first, which R already rejects.
    expect_error(convert(list(substitutions = "A5G")), "subscript out of bounds")
    expect_error(convert(list(insertions = "5:a")), "subscript out of bounds")
    expect_equal(convert(list(missings = "4")), "acgn")
    expect_equal(convert(list(missings = "3-2")), "acgt")
    expect_equal(convert(list(alignment_start = 5L)), "")
    expect_equal(convert(list(alignment_end = 9L)), "acgt")
})

test_that("sequence computed fields and QC sorting", {
    seq <- seqdb_model$Seq$new(
        sample_id = A, protocol_id = A,
        contigs = list(list(seq = "a", length = 10L), list(seq = "c", length = 4L))
    )
    expect_true(seq$is_available)
    expect_equal(
        c(seq$n_contigs, seq$length, seq$max_contig_length, seq$min_contig_length,
            seq$median_contig_length, seq$n50),
        c(2, 14, 10, 4, 7, 10)
    )
    expect_equal(seq$get_ref_seq_ids(), character())
    seq$qc_result_machine <- "PASS"
    expect_equal(seq$qc_result, "PASS")
    seq$qc_result_human <- "WARN"
    seq$qc_score <- 2
    expect_equal(seqdb_model$Seq$get_sort_key(seq), c(3, 2))
    read_set <- seqdb_model$ReadSet$new(protocol_id = A, sample_id = A)
    expect_false(read_set$is_available)
    locus_set <- seqdb_model$LocusSet$new(name = "n", code = "c", locus_ids = c(A, B))
    expect_equal(locus_set$n_loci, 2L)
    distance <- seqdb_model$SeqDistance$new(
        sample_id = A, seq_profile_id = A, protocol_id = A, content = sprintf('{"%s": 2}', B),
        format = "PROFILE_DISTANCE_MAP"
    )
    expect_equal(distance$get_profile_distance_map(), stats::setNames(2, B))
})

test_that("sequence profiles decode their content", {
    profile <- function(type, format, content) {
        seqdb_model$SeqProfile$new(
            protocol_id = A, sample_id = A, seq_profile_type = type, format = format,
            content = content, content_hash = A
        )
    }
    allele <- profile(
        "ALLELE", "ORDERED_ALLELE_IDS",
        "AAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAA="
    )
    expect_equal(allele$get_allele_ids(), c(A, NA))
    expect_null(allele$get_allele_id_bytes()[[2L]])
    expect_equal(dim(allele$get_allele_array()), c(2L, 16L))
    expect_equal(allele$get_n_loci(), 1L)
    nextclade <- profile("SNP", "NEXTCLADE", paste0(
        '{"substitutions": "A5G,C2T", "non_acgtns": "R:7-8", "missings": "9",',
        ' "alignment_start": 3, "alignment_end": 18}'
    ))
    expect_equal(nextclade$get_snps()$position, c(2L, 5L, 7L, 8L))
    expect_equal(
        nextclade$get_missing_seq_ranges(20L),
        data.frame(start = c(1L, 9L, 19L), end = c(2L, 9L, 20L))
    )
    expect_equal(nextclade$get_aligned_nucleotide_seq(), nextclade$content)
    expect_equal(
        profile("MLVA", "ORDERED_REPEAT_NUMBERS", "[3, -1]")$get_repeat_numbers(), c(3L, -1L)
    )
    expect_equal(
        profile("KMER", "KMER_FREQUENCY_MAP", '{"ac": 0.5}')$get_kmer_frequency_map(),
        c(ac = 0.5)
    )
})

test_that("protocols and categories for upload convert to models", {
    upload <- seqdb_model$ProtocolForUpload$new(
        code = "p", name = "p", protocol_type = "SEQ_DISTANCE",
        seq_distance_type = "SNP_HAMMING", ref_seq_id = A, git_commit_hash = "abc"
    )
    expect_equal(upload$get_derived_id(), "dcbcde49-4b60-5e2f-bb15-a0e0813d3d3b")
    protocol <- upload$to_protocol()
    expect_equal(protocol$class_id(), "seqdb_Protocol")
    expect_equal(protocol$get_seq_profile_type_for_distance_protocol(), "SNP")
    expect_equal(seqdb_model$Protocol$get_set_field("SEQ_PROFILE", "SNP"), "ref_seq_id")
    category <- seqdb_model$SeqCategoryForUpload$new(
        seq_category_set_id = A, seq_category_set_code = "set", code = "code", name = "n"
    )$to_seq_category()
    expect_equal(category$id, "ad2e0b17-cb63-59da-9159-f45249c63b6c")
    expect_null(category$seq_category_set)
})
