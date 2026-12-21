# sequences

`sequences` is an educational package used to teach R/Bioconductor package
development. It provides:

- `DnaSeq` and `RnaSeq`: simple S4 classes for DNA and RNA sequences.
- `TaxDNAStringSet`: an extension of the `DNAStringSet` class that includes the
taxonomy of each sequence.
- Functions to read FASTA files, calculate GC content, and transcribe DNA.

**NOTE:** For real analyses of biological sequences, use
[Biostrings](https://bioconductor.org/packages/Biostrings) instead.

## Installation

You can install `sequences` from the folder that contains its source code with:

```r
# install.packages("remotes")
remotes::install_local("sequences")
```

## Example

```r
library(sequences)

# Read sequences from a FASTA file
fasta_file <- system.file("extdata", "plant_rbcL.fasta", package = "sequences")
rbcl <- readFasta(fasta_file)

# Calculate GC content
gcContent(rbcl)
```

## Acknowledgements

This package is an updated version of
[sequences](https://codeberg.org/lgatto/sequences), created by Laurent Gatto and
Robert Stojnic to teach object-oriented programming and package development.
