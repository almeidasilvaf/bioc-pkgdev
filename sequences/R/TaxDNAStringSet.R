#' Create and use `TaxDNAStringSet` objects
#'
#' @param x For `TaxDNAStringSet()`, a named
#'     [DNAStringSet][Biostrings::DNAStringSet-class] object. For all other
#'     functions, a `TaxDNAStringSet` object.
#' @param taxonomy A data frame with one column for each taxonomic rank (e.g.,
#'     `species`, `family`, `order`). Row names must contain all names in `x`,
#'     but rows can be in any order. See [TaxDNAStringSet-class] for the
#'     allowed ranks.
#' @param rank Character of length 1 with the name of a taxonomic rank.
#' @param value For `subsetByTaxon()`, a character vector with the taxa to
#'     keep. For `names<-`, a character vector with the new sequence names.
#' @param object A `TaxDNAStringSet` object.
#'
#' @return
#' * `TaxDNAStringSet()` and `subsetByTaxon()`: a `TaxDNAStringSet` object.
#' * `taxonomy()`: a [DataFrame][S4Vectors::DataFrame-class] with one row per
#'   sequence (with sequence names as row names), and one column for each
#'   taxonomic rank.
#' * `names(x) <- value`: the object `x` with new names, in both the
#'   sequences and the taxonomy.
#' * `show()`: called to print the object, returns `NULL` invisibly.
#'
#' @name TaxDNAStringSet
#' @export
#' @importFrom methods is new
#' @importFrom S4Vectors DataFrame
#'
#' @examples
#' # Load sequences and their taxonomy
#' fasta_file <- system.file(
#'     "extdata", "plant_rbcL.fasta", package = "sequences"
#' )
#' rbcl <- Biostrings::readDNAStringSet(fasta_file)
#' data(plant_taxonomy)
#'
#' # Create a TaxDNAStringSet object
#' tax_rbcl <- TaxDNAStringSet(rbcl, plant_taxonomy)
#' tax_rbcl
#'
#' # Get taxonomy and select grasses
#' taxonomy(tax_rbcl)
#' subsetByTaxon(tax_rbcl, rank = "family", value = "Poaceae")
TaxDNAStringSet <- function(x, taxonomy) {
    if(!is(x, "DNAStringSet") || is.null(names(x))) {
        stop("'x' must be a DNAStringSet object with names.")
    }
    if(anyDuplicated(rownames(taxonomy))) {
        stop("'taxonomy' cannot have duplicated row names.")
    }
    idx <- match(names(x), rownames(taxonomy))
    if(anyNA(idx)) {
        stop(
            "Sequences not found in 'taxonomy': ",
            paste(names(x)[is.na(idx)], collapse = ", ")
        )
    }

    # Sort rows to match the sequences
    taxonomy <- DataFrame(taxonomy)[idx, , drop = FALSE]
    tax_seqs <- new("TaxDNAStringSet", x, taxonomy = taxonomy)

    tax_seqs
}

#' @rdname TaxDNAStringSet
#' @export
setMethod("taxonomy", "TaxDNAStringSet", function(x) x@taxonomy)

#' @rdname TaxDNAStringSet
#' @export
#' @importFrom S4Vectors parallel_slot_names
#' @importFrom methods callNextMethod
setMethod("parallel_slot_names", "TaxDNAStringSet", function(x) {
    # New slots go last: length() is obtained from the first one
    slot_names <- c(callNextMethod(), "taxonomy")

    slot_names
})

#' @rdname TaxDNAStringSet
#' @export
#' @importFrom BiocBaseUtils setSlots
setReplaceMethod("names", "TaxDNAStringSet", function(x, value) {
    x <- callNextMethod()
    tax <- taxonomy(x)
    rownames(tax) <- names(x)
    x <- setSlots(x, taxonomy = tax)

    x
})

#' @rdname TaxDNAStringSet
#' @export
setMethod("show", "TaxDNAStringSet", function(object) {
    callNextMethod()
    ranks <- colnames(taxonomy(object))
    cat("taxonomy:", paste(ranks, collapse = ", "), "\n")
})

#' @rdname TaxDNAStringSet
#' @export
subsetByTaxon <- function(x, rank, value) {
    tax <- taxonomy(x)
    if(!rank %in% colnames(tax)) {
        stop("'", rank, "' is not a column of the taxonomy data.")
    }
    selected <- x[tax[[rank]] %in% value]

    selected
}
