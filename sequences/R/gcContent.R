#' Calculate the GC content of sequences
#'
#' The GC content is the proportion of G and C in a sequence.
#'
#' @param x Sequences, as a character vector, a `DnaSeq` or `RnaSeq` object, or
#'     an [XStringSet][Biostrings::XStringSet-class] object (e.g.,
#'     `DNAStringSet`).
#'
#' @return A numeric vector with the GC content of each sequence (from 0 to 1),
#'     with the same names as the sequences. Empty sequences return `NaN`.
#'
#' @name gcContent
#'
#' @examples
#' gcContent(c(gene1 = "ATGGCC", gene2 = "ATAT"))
#'
#' dna <- DnaSeq(c(gene1 = "ATGGCC", gene2 = "ATAT"))
#' gcContent(dna)
NULL

#' @rdname gcContent
#' @export
setMethod("gcContent", "character", function(x) {
    if(anyNA(x)) stop("'x' cannot contain missing values.")

    gc <- gcCountCpp(x)
    cont <- gc / nchar(x)

    cont
})

#' @rdname gcContent
#' @export
setMethod("gcContent", "GenericSeq", function(x) {
    cont <- gcContent(as.character(x))
    cont
})

#' @rdname gcContent
#' @export
#' @importFrom Biostrings letterFrequency
#' @importClassesFrom Biostrings XStringSet
setMethod("gcContent", "XStringSet", function(x) {
    gc <- letterFrequency(x, letters = "GC", as.prob = TRUE)
    cont <- gc[, 1]
    names(cont) <- names(x)

    cont
})
