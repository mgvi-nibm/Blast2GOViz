###############################################################
##
## Blast2GOViz
##
## Script:
##     01_read_blast2go.R
##
## Purpose:
##     Import and validate Blast2GO annotation tables.
##
## Author:
##     Mohd Noor Mat Isa
##
## Version:
##     0.1.0
##
###############################################################

library(readr)
library(dplyr)
library(stringr)
library(tibble)

#--------------------------------------------------------------
# Required Blast2GO columns
#--------------------------------------------------------------

.required_columns <- c(
    "Tags",
    "SeqName",
    "Description",
    "Length",
    "#Hits",
    "e-Value",
    "sim mean",
    "#GO",
    "GO IDs",
    "GO Names",
    "Enzyme Codes",
    "Enzyme Names",
    "InterPro IDs",
    "InterPro GO IDs",
    "InterPro GO Names"
)

#--------------------------------------------------------------
# Read Blast2GO annotation table
#
# Args:
#     file : Blast2GO TSV file
#
# Returns:
#     Blast2GO object
#
#--------------------------------------------------------------

read_blast2go <- function(file){

    if(!file.exists(file)){
        stop("File does not exist:\n", file)
    }

    message("----------------------------------------")
    message("Blast2GOViz")
    message("----------------------------------------")
    message("Reading Blast2GO table...")
    message(basename(file))

    tbl <- read_tsv(
        file,
        show_col_types = FALSE,
        progress = FALSE,
        na = c("", "NA", "-")
    )

    missing_cols <- setdiff(.required_columns, names(tbl))

    if(length(missing_cols) > 0){

        stop(
            paste(
                "Missing required columns:",
                paste(missing_cols, collapse=", ")
            )
        )

    }

    names(tbl) <- names(tbl) |>
        str_replace_all(" ", "_") |>
        str_replace_all("#", "N") |>
        str_replace_all("-", "_") |>
        str_replace_all("\\.", "_")

    blast <- list(

        data = tbl,

        metadata = list(

            filename = basename(file),

            filepath = normalizePath(file),

            imported = Sys.time(),

            n_transcripts = nrow(tbl),

            n_columns = ncol(tbl)

        )

    )

    class(blast) <- "Blast2GO"

    message("Finished.")
    message("Transcripts : ", nrow(tbl))
    message("Columns     : ", ncol(tbl))

    return(blast)

}
