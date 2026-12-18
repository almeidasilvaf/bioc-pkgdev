# Functions `gcContent()` and `readFasta()` as we leave them at the end of
# chapter 3, before we introduce S4 classes in chapter 6.

gcContent <- function(x) {
    if(!is.character(x)) stop("'x' must be a character vector.")
    if(anyNA(x)) stop("'x' cannot contain missing values.")

    gc <- nchar(gsub("[^GCgc]", "", x))
    cont <- gc / nchar(x)

    cont
}

readFasta <- function(file) {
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
    seqs <- setNames(toupper(seqs), ids)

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
