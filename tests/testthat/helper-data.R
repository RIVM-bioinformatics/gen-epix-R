# IDs shared by the test files.

ID <- "00000000-0000-4000-8000-000000000001"
ID2 <- "00000000-0000-4000-8000-000000000002"


# The IDs of the model member tests, whose expected hashes use them.
A <- "00000000-0000-0000-0000-000000000001"
B <- "00000000-0000-0000-0000-000000000002"

# A SeqDB batch of two samples that share some of their reference data.
sample_batch <- function() {
    profile <- function(ids) {
        list(
            protocol_id = A, seq_profile_type = "ALLELE", format = "ORDERED_ALLELE_IDS",
            content = "", content_hash = A, allele_ids = ids
        )
    }
    sample <- function(id, ids) {
        list(
            id = id, sample = list(id = id, provider_id = A, created_in_data_collection_id = A),
            seq_profiles = list(profile(ids))
        )
    }
    seqdb_model$SampleBatchForUpload$new(
        samples = list(sample(A, list(A, NULL)), sample(B, list(B))),
        alleles = list(
            list(id = A, seq = "acgt", locus_id = A),
            list(id = B, seq = "acgta", locus_id = A)
        ),
        protocols = list(
            list(id = A, code = "used", name = "u", protocol_type = "ASSEMBLY",
                git_commit_hash = "x", git_repository_uri = "u"),
            list(id = B, code = "unused", name = "n", protocol_type = "ASSEMBLY",
                git_commit_hash = "x", git_repository_uri = "u")
        ),
        seq_categories = list(list(seq_category_set_code = "s", code = "c", name = "c"))
    )
}
