# Create a toy FASTA file with 2 sequences, one of them in multiple lines
fasta_file <- tempfile(fileext = ".fasta")
writeLines(c(">gene1", "ATGG", "cc", ">gene2", "ATAT"), fasta_file)

test_that("readFasta() reads all sequences", {
    seqs <- readFasta(fasta_file)

    expect_s4_class(seqs, "DnaSeq")
    expect_equal(as.character(seqs), c(gene1 = "ATGGCC", gene2 = "ATAT"))
})

test_that("readFasta() keeps records without a sequence", {
    empty_record <- tempfile(fileext = ".fasta")
    writeLines(c(">gene1", ">gene2", "ATAT"), empty_record)

    expect_equal(
        as.character(readFasta(empty_record)), c(gene1 = "", gene2 = "ATAT")
    )
})

test_that("readFasta() reads RNA sequences", {
    rna_file <- tempfile(fileext = ".fasta")
    writeLines(c(">rna1", "AUGG"), rna_file)

    expect_s4_class(readFasta(rna_file, type = "RNA"), "RnaSeq")
    expect_error(readFasta(rna_file, type = "DNA"), "not in the alphabet: U")
})

test_that("readFasta() throws errors for invalid input", {
    not_fasta <- tempfile()
    writeLines("ATGGCC", not_fasta)
    empty_file <- tempfile()
    file.create(empty_file)

    expect_error(readFasta("file_that_does_not_exist.fa"), "File not found")
    expect_error(readFasta(1), "must be a character")
    expect_error(readFasta(c("a.fa", "b.fa")), "length 1")
    expect_error(readFasta(not_fasta), "not a FASTA file")
    expect_error(readFasta(empty_file), "not a FASTA file")
})
