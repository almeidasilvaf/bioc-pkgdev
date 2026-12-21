#' Work with DNA and RNA sequences
#'
#' Functions to access and process the data stored in `DnaSeq` and
#' `RnaSeq` objects.
#'
#' @param x,object A `DnaSeq` or `RnaSeq` object.
#' @param value A character vector with new sequence identifiers (`id<-`) or
#'     sequences (`seqs<-`).
#' @param i Indices of the sequences to keep (numeric or logical).
#' @param j,drop Ignored.
#' @param ... Additional arguments, currently ignored.
#'
#' @return
#' * `id()`: a character vector with sequence identifiers.
#' * `id(x) <- value`: the object `x` with new identifiers.
#' * `seqs()`: a character vector with the sequences.
#' * `seqs(x) <- value`: the object `x` with new sequences.
#' * `alphabet()`: a character vector with the letters that are allowed.
#' * `length()`: an integer with the number of sequences.
#' * `width()`: an integer vector with the length of each sequence.
#' * `as.character()`, `as(x, "character")`: a named character vector of
#'     sequences.
#' * `as(x, "DNAStringSet")`, `as(x, "RNAStringSet")`: a `DNAStringSet`
#'     (from `DnaSeq`) or `RNAStringSet` (from `RnaSeq`) object.
#' * `x[i]`: an object of the same class as `x`, with the selected sequences.
#' * `reverseComplement()`: an object of the same class as `x`.
#' * `transcribe()`: an `RnaSeq` object.
#' * `show()`: called to print the object, returns `NULL` invisibly.
#'
#' @name sequence-methods
#'
#' @examples
#' dna <- DnaSeq(c(gene1 = "ATGGCC", gene2 = "ATGTTTCCC"))
#' id(dna)
#' seqs(dna)
#' width(dna)
#' dna[2]
#' reverseComplement(dna)
#' transcribe(dna)
#' as(dna, "DNAStringSet")
NULL

#' @rdname sequence-methods
#' @export
setGeneric("id", function(x, ...) standardGeneric("id"))

#' @rdname sequence-methods
#' @export
setGeneric("id<-", function(x, value) standardGeneric("id<-"))

#' @rdname sequence-methods
#' @export
setGeneric("seqs", function(x, ...) standardGeneric("seqs"))

#' @rdname sequence-methods
#' @export
setGeneric("seqs<-", function(x, value) standardGeneric("seqs<-"))

#' @rdname sequence-methods
#' @export
setGeneric("transcribe", function(x, ...) standardGeneric("transcribe"))

#' @rdname gcContent
#' @export
setGeneric("gcContent", function(x) standardGeneric("gcContent"))

#' @rdname TaxDNAStringSet
#' @export
setGeneric("taxonomy", function(x) standardGeneric("taxonomy"))
