#' Taxonomy of six plant species
#'
#' Taxonomic information on the species in the file
#' `inst/extdata/plant_rbcL.fasta`, which contains sequences of the *rbcL* gene.
#'
#' @format A data frame with 6 rows (one per species) and 4 columns. Row names
#' are the NCBI accessions of the chloroplast genomes, which are also the names
#' of the sequences in the FASTA file.
#' \describe{
#'   \item{species}{Character, species name.}
#'   \item{genus}{Character, genus name.}
#'   \item{family}{Character, family name.}
#'   \item{order}{Character, order name.}
#' }
#'
#' @source NCBI RefSeq. See `inst/scripts/make-plant_rbcL.R` for the code
#'     used to create it.
#'
#' @usage data(plant_taxonomy)
#'
#' @return A data frame.
#'
#' @examples
#' data(plant_taxonomy)
#' plant_taxonomy
"plant_taxonomy"
