#' Classes for DNA and RNA sequences
#'
#' `GenericSeq` is a virtual class that defines what all sequences have in
#' common. `DnaSeq` and `RnaSeq` extend it, and they only differ in the letters
#' that are allowed. Use the functions `DnaSeq()` and `RnaSeq()` to
#' create objects.
#'
#' @slot id Character vector with sequence identifiers.
#' @slot sequence Character vector with sequences, in upper case. It must have
#'     the same length as `id`.
#' @slot alphabet Character vector with the letters allowed in the sequences.
#'
#' @param sequence A character vector of sequences. Lower case letters are
#'     converted to upper case.
#' @param id A character vector of sequence identifiers. Default:
#'     the names of `sequence`, or "seq1", "seq2", etc if there are no names.
#'
#' @return `DnaSeq()` returns a `DnaSeq` object, and `RnaSeq()` returns an
#'     `RnaSeq` object.
#'
#' @seealso [id()] and [transcribe()] for what you can do with these objects.
#'
#' @name GenericSeq-class
#' @aliases GenericSeq
#' @exportClass GenericSeq
#'
#' @examples
#' DnaSeq(c(gene1 = "ATGGCC", gene2 = "ATGTTTCCC"))
#' RnaSeq("AUGGCC", id = "transcript1")
setClass(
    "GenericSeq",
    contains = "VIRTUAL",
    slots = c(
        id = "character",
        sequence = "character",
        alphabet = "character"
    ),
    validity = function(object) {
        msg <- character()
        if(length(object@id) != length(object@sequence)) {
            msg <- c(msg, "'id' and 'sequence' must have the same length.")
        }
        if(anyNA(object@id) || anyNA(object@sequence)) {
            msg <- c(msg, "'id' and 'sequence' cannot contain missing values.")
        }
        used <- unique(unlist(strsplit(object@sequence, "")))
        wrong <- setdiff(used, c(object@alphabet, NA))
        if(length(wrong) > 0) {
            msg <- c(msg, paste(
                "Letters not in the alphabet:", paste(wrong, collapse = ", ")
            ))
        }
        if(length(msg) == 0) msg <- TRUE

        msg
    }
)

#' @rdname GenericSeq-class
#' @exportClass DnaSeq
setClass(
    "DnaSeq",
    contains = "GenericSeq",
    prototype = prototype(alphabet = c("A", "C", "G", "T"))
)

#' @rdname GenericSeq-class
#' @exportClass RnaSeq
setClass(
    "RnaSeq",
    contains = "GenericSeq",
    prototype = prototype(alphabet = c("A", "C", "G", "U"))
)

# Taxonomic ranks allowed as columns of the slot 'taxonomy', from the highest
# to the lowest
.validRanks <- function() {
    ranks <- c(
        "domain",
        "superkingdom", "kingdom", "subkingdom",
        "superphylum", "phylum", "subphylum",
        "superclass", "class", "subclass",
        "superorder", "order", "suborder",
        "superfamily", "family", "subfamily",
        "genus", "subgenus",
        "species", "subspecies"
    )

    ranks
}

#' DNA sequences with taxonomic information
#'
#' The `TaxDNAStringSet` class extends
#' [DNAStringSet][Biostrings::DNAStringSet-class] with a data frame that
#' contains the taxonomy of each sequence.
#'
#' @slot taxonomy A [DataFrame][S4Vectors::DataFrame-class] with one row per
#'     sequence, and one column per taxonomic rank. Row names must be
#'     identical to the names of the sequences. Allowed ranks are `domain`,
#'     `kingdom`, `phylum`, `class`, `order`, `family`, `genus`, and
#'     `species`, and the following `super` and `sub` ranks:
#'     `superkingdom`, `subkingdom`, `superphylum`, `subphylum`, `superclass`,
#'     `subclass`, `superorder`, `suborder`, `superfamily`, `subfamily`,
#'     `subgenus`, and `subspecies`.
#'
#' @name TaxDNAStringSet-class
#' @importClassesFrom Biostrings DNAStringSet
#' @importClassesFrom S4Vectors DataFrame
#' @exportClass TaxDNAStringSet
setClass(
    "TaxDNAStringSet",
    contains = "DNAStringSet",
    slots = c(taxonomy = "DataFrame"),
    validity = function(object) {
        msg <- character()
        if(nrow(object@taxonomy) != length(object)) {
            msg <- c(msg, "'taxonomy' must have one row per sequence.")
        } else if(!identical(rownames(object@taxonomy), names(object))) {
            msg <- c(msg, "Row names of 'taxonomy' must be the sequence names.")
        }
        invalid <- setdiff(colnames(object@taxonomy), .validRanks())
        if(length(invalid) > 0) {
            msg <- c(msg, paste(
                "Invalid taxonomic ranks:", paste(invalid, collapse = ", ")
            ))
        }
        if(length(msg) == 0) msg <- TRUE

        msg
    }
)
