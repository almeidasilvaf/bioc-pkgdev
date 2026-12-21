#' Read sequences from a FASTA file
#'
#' @param file Character of length 1 with the path to a FASTA file.
#' @param type Character indicating the type of sequences in the file.
#'     One of "DNA" or "RNA". Default: "DNA".
#'
#' @return A `DnaSeq` object if `type = "DNA"`, or an `RnaSeq` object if
#'     `type = "RNA"`.
#'
#' @export
#'
#' @examples
#' fasta_file <- system.file(
#'     "extdata", "plant_rbcL.fasta", package = "sequences"
#' )
#' readFasta(fasta_file)
readFasta <- function(file, type = c("DNA", "RNA")) {
    type <- match.arg(type)
    .checkFile(file)

    lines <- readLines(file)

    # Headers start with '>', and mark the beginning of each sequence
    is_header <- startsWith(lines, ">")
    if(length(lines) == 0 || !is_header[1]) {
        stop("'file' is not a FASTA file: the first line must start with '>'.")
    }

    # Paste lines that belong to the same sequence
    record <- factor(cumsum(is_header))
    seqs <- vapply(
        split(lines[!is_header], record[!is_header]),
        paste, character(1), collapse = ""
    )
    ids <- sub("^>", "", lines[is_header])

    # Create an object of the right class
    if(type == "DNA") {
        seqs <- DnaSeq(seqs, id = ids)
    } else {
        seqs <- RnaSeq(seqs, id = ids)
    }

    seqs
}

# Check if `file` is the path to an existing file
.checkFile <- function(file) {
    if(!is.character(file) || length(file) != 1) {
        stop("'file' must be a character of length 1.")
    }
    if(!file.exists(file)) {
        stop("File not found: ", file)
    }
    invisible(TRUE)
}
