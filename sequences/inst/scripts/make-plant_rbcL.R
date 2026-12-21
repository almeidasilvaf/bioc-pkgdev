# Data in inst/extdata/plant_rbcL.fasta and data/plant_taxonomy.rda
# Source: NCBI RefSeq chloroplast genomes (https://www.ncbi.nlm.nih.gov/refseq/)

library(Biostrings)
library(here)

plant_taxonomy <- data.frame(
    species = c(
        "Arabidopsis thaliana", "Oryza sativa", "Zea mays",
        "Nicotiana tabacum", "Glycine max", "Vitis vinifera"
    ),
    genus = c(
        "Arabidopsis", "Oryza", "Zea",
        "Nicotiana", "Glycine", "Vitis"
    ),
    family = c(
        "Brassicaceae", "Poaceae", "Poaceae",
        "Solanaceae", "Fabaceae", "Vitaceae"
    ),
    order = c(
        "Brassicales", "Poales", "Poales",
        "Solanales", "Fabales", "Vitales"
    ),
    # Row names are NCBI accessions of chloroplast genomes
    row.names = c(
        "NC_000932", "NC_001320", "NC_001666",
        "NC_001879", "NC_007942", "NC_007957"
    )
)

# Download the CDS of one genome and keep the rbcL gene
getRbcl <- function(accession) {
    url <- paste0(
        "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi",
        "?db=nuccore&rettype=fasta_cds_na&retmode=text&id=", accession
    )
    cds <- readDNAStringSet(url)
    rbcl <- cds[grepl("[gene=rbcL]", names(cds), fixed = TRUE)]
    stopifnot(length(rbcl) == 1)
    Sys.sleep(1) # be nice to the NCBI servers
    rbcl
}

plant_rbcL <- do.call(c, lapply(rownames(plant_taxonomy), getRbcl))
names(plant_rbcL) <- rownames(plant_taxonomy)

# Save the sequences as raw data, and the data frame as an R object
writeXStringSet(plant_rbcL, here("inst", "extdata", "plant_rbcL.fasta"))
save(
    plant_taxonomy, file = here("data", "plant_taxonomy.rda"), compress = "xz"
)
