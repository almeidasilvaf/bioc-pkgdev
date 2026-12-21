dna <- DnaSeq(c(gene1 = "ATGGCC", gene2 = "atat"))

test_that("DnaSeq() and RnaSeq() create valid objects", {
    expect_s4_class(dna, "DnaSeq")
    expect_s4_class(dna, "GenericSeq")
    expect_s4_class(RnaSeq("AUGG"), "RnaSeq")
    expect_equal(id(DnaSeq(c("AT", "GC"))), c("seq1", "seq2"))
    expect_length(DnaSeq(), 0)
})

test_that("invalid objects cannot be created", {
    expect_error(DnaSeq("AUGG"), "not in the alphabet: U")
    expect_error(RnaSeq("ATGG"), "not in the alphabet: T")
    expect_error(DnaSeq("ATGG", id = c("a", "b")), "same length")
    expect_error(DnaSeq(NA_character_), "missing values")
    expect_error(new("GenericSeq"), "virtual class")
})

test_that("accessors return the data in the object", {
    expect_equal(id(dna), c("gene1", "gene2"))
    expect_equal(seqs(dna), c("ATGGCC", "ATAT"))
    expect_equal(as.character(dna), c(gene1 = "ATGGCC", gene2 = "ATAT"))
    expect_equal(alphabet(dna), c("A", "C", "G", "T"))
    expect_length(dna, 2)
    expect_equal(width(dna), c(6, 4))
})

test_that("objects can be coerced to other classes", {
    expect_equal(as(dna, "character"), as.character(dna))
    dna_set <- as(dna, "DNAStringSet")
    expect_s4_class(dna_set, "DNAStringSet")
    expect_equal(as.character(dna_set), as.character(dna))
    rna_set <- as(RnaSeq(c(tx1 = "AUGG")), "RNAStringSet")
    expect_s4_class(rna_set, "RNAStringSet")
})

test_that("identifiers and sequences can be replaced", {
    id(dna) <- c("a", "b")
    expect_equal(id(dna), c("a", "b"))
    expect_error(id(dna) <- "a", "same length")
    seqs(dna) <- c("ATGG", "CCCC")
    expect_equal(seqs(dna), c("ATGG", "CCCC"))
    expect_error(seqs(dna) <- c("ATGG", "AUGG"), "not in the alphabet")
})

test_that("objects can be subset", {
    expect_equal(as.character(dna[2]), c(gene2 = "ATAT"))
    expect_s4_class(dna[c(FALSE, TRUE)], "DnaSeq")
    expect_error(dna[3], "missing values")
})

test_that("sequences can be reverse complemented and transcribed", {
    rna <- transcribe(dna)

    expect_s4_class(rna, "RnaSeq")
    expect_equal(as.character(rna), c(gene1 = "AUGGCC", gene2 = "AUAU"))
    expect_equal(as.character(reverseComplement(dna))[["gene1"]], "GGCCAT")
    expect_equal(as.character(reverseComplement(rna))[["gene1"]], "GGCCAU")
    expect_equal(reverseComplement(reverseComplement(dna)), dna)
})

test_that("show() prints a summary of the object", {
    expect_output(show(dna), "DnaSeq object with 2 sequence")
    expect_output(show(dna[rep(1, 7)]), "and 2 more")
})
