#' @rdname GenericSeq-class
#' @export
#' @importFrom methods new
DnaSeq <- function(sequence = character(), id = names(sequence)) {
    if(is.null(id)) id <- sprintf("seq%d", seq_along(sequence))
    seqs <- new("DnaSeq", id = id, sequence = toupper(unname(sequence)))

    seqs
}

#' @rdname GenericSeq-class
#' @export
RnaSeq <- function(sequence = character(), id = names(sequence)) {
    if(is.null(id)) id <- sprintf("seq%d", seq_along(sequence))
    seqs <- new("RnaSeq", id = id, sequence = toupper(unname(sequence)))

    seqs
}

#' @rdname sequence-methods
#' @export
setMethod("id", "GenericSeq", function(x, ...) x@id)

#' @rdname sequence-methods
#' @export
#' @importFrom methods validObject
setReplaceMethod("id", "GenericSeq", function(x, value) {
    x@id <- value
    validObject(x)
    x
})

#' @rdname sequence-methods
#' @export
setMethod("seqs", "GenericSeq", function(x, ...) x@sequence)

#' @rdname sequence-methods
#' @export
setReplaceMethod("seqs", "GenericSeq", function(x, value) {
    x@sequence <- value
    validObject(x)
    x
})

#' @rdname sequence-methods
#' @export
#' @importFrom Biostrings alphabet
setMethod("alphabet", "GenericSeq", function(x, ...) x@alphabet)

#' @rdname sequence-methods
#' @export
#' @importFrom stats setNames
setMethod("as.character", "GenericSeq", function(x, ...) {
    seqs <- setNames(seqs(x), id(x))
    seqs
})

#' @rdname sequence-methods
#' @name coerce,GenericSeq,character-method
#' @exportMethod coerce
#' @importFrom methods coerce
setAs("GenericSeq", "character", function(from) as.character(from))

#' @rdname sequence-methods
#' @name coerce,DnaSeq,DNAStringSet-method
#' @importFrom Biostrings DNAStringSet
setAs("DnaSeq", "DNAStringSet", function(from) {
    dna_set <- DNAStringSet(as.character(from))
    dna_set
})

#' @rdname sequence-methods
#' @name coerce,RnaSeq,RNAStringSet-method
#' @importFrom Biostrings RNAStringSet
setAs("RnaSeq", "RNAStringSet", function(from) {
    rna_set <- RNAStringSet(as.character(from))
    rna_set
})

#' @rdname sequence-methods
#' @export
setMethod("length", "GenericSeq", function(x) {
    n <- length(seqs(x))
    n
})

#' @rdname sequence-methods
#' @export
#' @importFrom BiocGenerics width
setMethod("width", "GenericSeq", function(x) {
    seq_width <- nchar(seqs(x))
    seq_width
})

#' @rdname sequence-methods
#' @export
#' @importFrom BiocBaseUtils setSlots
setMethod("[", "GenericSeq", function(x, i, j, ..., drop = TRUE) {
    selected <- setSlots(x, id = id(x)[i], sequence = seqs(x)[i])
    selected
})

#' @rdname sequence-methods
#' @export
#' @importFrom methods show
#' @importFrom utils head
setMethod("show", "GenericSeq", function(object) {
    n <- length(object)
    cat(class(object), "object with", n, "sequence(s)\n")
    first <- head(seq_len(n), 5)
    cat(sprintf(
        "  %s: %s (%d nt)\n", id(object)[first],
        strtrim(as.character(object)[first], 30), width(object)[first]
    ), sep = "")
    if(n > 5) cat("  ... and", n - 5, "more\n")
})

# Reverse each string in a character vector
.reverseStrings <- function(x) {
    reversed <- vapply(
        strsplit(x, ""), function(s) paste(rev(s), collapse = ""), character(1)
    )

    reversed
}

#' @rdname sequence-methods
#' @export
#' @importFrom Biostrings reverseComplement
setMethod("reverseComplement", "DnaSeq", function(x, ...) {
    complement <- chartr("ACGT", "TGCA", seqs(x))
    revcomp <- setSlots(x, sequence = .reverseStrings(complement))

    revcomp
})

#' @rdname sequence-methods
#' @export
setMethod("reverseComplement", "RnaSeq", function(x, ...) {
    complement <- chartr("ACGU", "UGCA", seqs(x))
    revcomp <- setSlots(x, sequence = .reverseStrings(complement))

    revcomp
})

#' @rdname sequence-methods
#' @export
setMethod("transcribe", "DnaSeq", function(x, ...) {
    rna <- RnaSeq(chartr("T", "U", seqs(x)), id = id(x))
    rna
})
