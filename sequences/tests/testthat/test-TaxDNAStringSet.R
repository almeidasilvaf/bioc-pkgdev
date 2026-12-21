seqs <- Biostrings::DNAStringSet(c(s1 = "ATGG", s2 = "CCCC", s3 = "ATAT"))
tax <- data.frame(
    family = c("Poaceae", "Fabaceae", "Poaceae"),
    row.names = c("s3", "s1", "s2") # not in the same order as the sequences
)
x <- TaxDNAStringSet(seqs, tax)

test_that("TaxDNAStringSet() matches taxonomy to sequences by name", {
    expect_s4_class(x, "TaxDNAStringSet")
    expect_s4_class(x, "DNAStringSet")
    expect_equal(rownames(taxonomy(x)), c("s1", "s2", "s3"))
    expect_equal(taxonomy(x)$family, c("Fabaceae", "Poaceae", "Poaceae"))
})

test_that("TaxDNAStringSet() throws errors for invalid input", {
    dup <- S4Vectors::DataFrame(family = c("A", "B"), row.names = c("s1", "s1"))
    typo <- data.frame(famly = c("A", "B", "C"), row.names = c("s1", "s2", "s3"))

    expect_error(TaxDNAStringSet("ATGG", tax), "DNAStringSet")
    expect_error(TaxDNAStringSet(unname(seqs), tax), "with names")
    expect_error(TaxDNAStringSet(seqs, tax[-1, , drop = FALSE]), "not found.*s3")
    expect_error(TaxDNAStringSet(seqs, dup), "duplicated")
    expect_error(TaxDNAStringSet(seqs, typo), "Invalid taxonomic ranks: famly")
})

test_that("only ranks in the reference list are allowed", {
    sub_tax <- data.frame(
        subfamily = c("A", "B", "C"), superorder = c("D", "E", "F"),
        row.names = c("s1", "s2", "s3")
    )
    expect_s4_class(TaxDNAStringSet(seqs, sub_tax), "TaxDNAStringSet")

    fake_rank <- data.frame(
        superdomain = c("A", "B", "C"), row.names = c("s1", "s2", "s3")
    )
    expect_error(TaxDNAStringSet(seqs, fake_rank), "Invalid.*superdomain")
})

test_that("taxonomy follows the sequences", {
    expect_equal(taxonomy(x[c(3, 1)])$family, c("Poaceae", "Fabaceae"))
    expect_equal(rownames(taxonomy(rev(x))), c("s3", "s2", "s1"))
    expect_equal(nrow(taxonomy(c(x, x))), 6)
})

test_that("renaming sequences also renames the taxonomy", {
    names(x) <- c("a", "b", "c")
    expect_equal(rownames(taxonomy(x)), c("a", "b", "c"))
    expect_true(validObject(x))
})

test_that("invalid objects are detected", {
    x@taxonomy <- x@taxonomy[1:2, , drop = FALSE]
    expect_error(validObject(x), "one row per sequence")
})

test_that("subsetByTaxon() selects sequences", {
    expect_named(subsetByTaxon(x, "family", "Poaceae"), c("s2", "s3"))
    expect_error(subsetByTaxon(x, "genus", "Zea"), "not a column")
})

test_that("show() includes the taxonomic ranks", {
    expect_output(show(x), "taxonomy: family")
})
