test_that("gcContent() returns the proportion of G and C", {
    seqs <- c(gene1 = "ATGGCC", gene2 = "ATAT", gene3 = "GCGC")

    expect_equal(gcContent(seqs), c(gene1 = 4 / 6, gene2 = 0, gene3 = 1))
})

test_that("gcContent() handles edge cases", {
    expect_equal(gcContent("atggcc"), gcContent("ATGGCC"))
    expect_equal(gcContent(""), NaN)
    expect_length(gcContent(character()), 0)
    expect_error(gcContent(c("ATGG", NA)), "missing values")
})

test_that("gcContent() returns the same result for all classes", {
    seqs <- c(gene1 = "ATGGCC", gene2 = "ATAT")

    expect_equal(gcContent(DnaSeq(seqs)), gcContent(seqs))
    expect_equal(gcContent(Biostrings::DNAStringSet(seqs)), gcContent(seqs))
})
