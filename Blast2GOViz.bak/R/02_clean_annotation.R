
###############################################################
##
## Blast2GOViz
##
## Script:
##     02_clean_annotation.R
##
## Purpose:
##     Clean and normalize Blast2GO annotations into
##     tidy tables for downstream analyses.
##
## Author:
##     Mohd Noor Mat Isa
##
## Version:
##     0.2.0
##
###############################################################

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(tibble)

clean_raw <- function(tbl){

    tbl %>%

        mutate(

            across(

                where(is.character),

                ~str_trim(.x)

            )

        ) %>%

        mutate(

            across(

                where(is.character),

                ~na_if(.x,"")

            )

        ) %>%

        distinct()

}

extract_gene_table <- function(tbl){

    tbl %>%

        transmute(

            SeqName,

            Description,

            Length,

            Hits = NHits,

            GO_Count = NGO,

            Has_GO = !is.na(GO_IDs),

            Has_EC = !is.na(Enzyme_Codes),

            Has_InterPro = !is.na(InterPro_IDs)

        )

}

clean_annotation <- function(blast){

    stopifnot(inherits(blast,"Blast2GO"))

    tbl <- clean_raw(blast$data)

    blast$raw <- tbl

    blast$genes <- extract_gene_table(tbl)

    blast$go <- extract_go_table(tbl)

    blast$enzyme <- extract_ec_table(tbl)

    blast$interpro <- extract_interpro_table(tbl)

    blast$metadata <- build_metadata(blast)

    blast$log <- validate_annotation(blast)

    return(blast)

}

#--------------------------------------------------------------
# Extract GO annotations into tidy format
#
# Args:
#   tbl : cleaned Blast2GO raw table
#
# Returns:
#   tibble
#
#--------------------------------------------------------------

extract_go_table <- function(tbl){

    go_tbl <- tbl %>%

        select(
            SeqName,
            GO_IDs,
            GO_Names
        ) %>%

        filter(!is.na(GO_IDs))

    results <- purrr::map_dfr(
        seq_len(nrow(go_tbl)),
        function(i){

            ids <- str_split(
                go_tbl$GO_IDs[i],
                ";"
            )[[1]]

            names <- str_split(
                go_tbl$GO_Names[i],
                ";"
            )[[1]]

            ## keep matching length

            n <- min(length(ids), length(names))

            ids <- ids[1:n]
            names <- names[1:n]

            domain <- case_when(

                str_starts(ids,"P:") ~ "BP",

                str_starts(ids,"F:") ~ "MF",

                str_starts(ids,"C:") ~ "CC",

                TRUE ~ NA_character_

            )

            ids <- str_remove(ids,"^[PFC]:")

            tibble(

                SeqName = go_tbl$SeqName[i],

                GO_ID = ids,

                GO_Name = names,

                Domain = domain

            )

        }

    )

    results %>%

        distinct()

}

validate_go_table <- function(go){

    message("--------------------------------")

    message("GO validation")

    message("--------------------------------")

    message("Rows          : ", nrow(go))

    message("Unique genes  : ", n_distinct(go$SeqName))

    message("Unique GO     : ", n_distinct(go$GO_ID))

    message("BP            : ", sum(go$Domain=="BP"))

    message("MF            : ", sum(go$Domain=="MF"))

    message("CC            : ", sum(go$Domain=="CC"))

}

#--------------------------------------------------------------
# Extract Enzyme Code (EC) annotations into tidy format
#
# Args:
#   tbl : cleaned Blast2GO raw table
#
# Returns:
#   tibble
#
#--------------------------------------------------------------

extract_ec_table <- function(tbl){

    ec_tbl <- tbl %>%

        select(
            SeqName,
            Enzyme_Codes,
            Enzyme_Names
        ) %>%

        filter(!is.na(Enzyme_Codes))

    results <- purrr::map_dfr(
        seq_len(nrow(ec_tbl)),
        function(i){

            ec_codes <- split_semicolon(
                ec_tbl$Enzyme_Codes[i]
            )

            ec_names <- split_semicolon(
                ec_tbl$Enzyme_Names[i]
            )

            paired <- safe_pair(
                ec_codes,
                ec_names
            )

            paired %>%

                transmute(

                    SeqName = ec_tbl$SeqName[i],

                    EC = id,

                    Enzyme_Name = name,

                    EC_Class = ec_class(id)

                )

        }

    )

    results %>%

        distinct() %>%

        arrange(
            SeqName,
            EC
        )

}

validate_ec_table <- function(ec){

    cat("\n")
    cat("------------------------------------\n")
    cat("EC Validation\n")
    cat("------------------------------------\n")

    cat("Rows            :", nrow(ec), "\n")
    cat("Genes           :", n_distinct(ec$SeqName), "\n")
    cat("Unique EC       :", n_distinct(ec$EC), "\n")
    cat("Unique Enzymes  :", n_distinct(ec$Enzyme_Name), "\n")

    cat("\nEC Classes\n")

    print(
        ec %>%
            count(
                EC_Class,
                sort = TRUE
            )
    )

}

clean_annotation <- function(blast){

    stopifnot(inherits(blast, "Blast2GO"))

    blast$raw <- clean_raw(blast$raw)

    blast$genes <- extract_gene_table(blast$raw)

    blast$go <- extract_go_table(blast$raw)

    blast$enzyme <- extract_ec_table(blast$raw)

    blast$interpro <- extract_interpro_table(blast$raw)

    blast$metadata <- build_metadata(blast)

    blast$log <- validate_annotation(blast)

    blast
}

#--------------------------------------------------------------
# Extract InterPro annotations into tidy format
#
# Args:
#   tbl : cleaned Blast2GO raw table
#
# Returns:
#   tibble
#
#--------------------------------------------------------------

extract_interpro_table <- function(tbl){

    ipr_tbl <- tbl %>%

        select(
            SeqName,
            InterPro_IDs,
            InterPro_GO_IDs,
            InterPro_GO_Names
        ) %>%

        filter(!is.na(InterPro_IDs))

    results <- purrr::map_dfr(

        seq_len(nrow(ipr_tbl)),

        function(i){

            ipr <- split_semicolon(
                ipr_tbl$InterPro_IDs[i]
            )

            go <- split_semicolon(
                ipr_tbl$InterPro_GO_IDs[i]
            )

            name <- split_semicolon(
                ipr_tbl$InterPro_GO_Names[i]
            )

            n <- max(
                length(ipr),
                length(go),
                length(name)
            )

            tibble(

                SeqName = rep(ipr_tbl$SeqName[i], n),

                InterPro_ID = c(ipr, rep(NA, n-length(ipr))),

                GO_ID = c(go, rep(NA, n-length(go))),

                GO_Name = c(name, rep(NA, n-length(name)))

            )

        }

    )

    results %>%

        distinct() %>%

        arrange(
            SeqName,
            InterPro_ID
        )

}

validate_interpro_table <- function(ipr){

    cat("\n")
    cat("-------------------------------------\n")
    cat("InterPro Validation\n")
    cat("-------------------------------------\n")

    cat("Rows              :", nrow(ipr), "\n")
    cat("Genes             :", n_distinct(ipr$SeqName), "\n")
    cat("Unique Domains    :", n_distinct(ipr$InterPro_ID), "\n")
    cat("GO Terms          :", n_distinct(ipr$GO_ID), "\n")

}

build_metadata <- function(blast){

    list(

        version = "0.5.0",

        created = Sys.time(),

        filename = blast$metadata$filename,

        transcripts = nrow(blast$genes),

        annotated = sum(blast$genes$Has_GO),

        annotation_rate =
            round(
                100 *
                sum(blast$genes$Has_GO) /
                nrow(blast$genes),
                2
            ),

        go_total = nrow(blast$go),

        go_unique = dplyr::n_distinct(
            blast$go$GO_ID
        ),

        ec_total = nrow(blast$ec),

        ec_unique = dplyr::n_distinct(
            blast$ec$EC
        ),

        interpro_total = nrow(blast$interpro),

        interpro_unique =
            dplyr::n_distinct(
                blast$interpro$InterPro_ID
            )

    )

}

list(

    package = list(

        name = "Blast2GOViz",

        version = "1.0.0"

    ),

    file = list(

        filename = "...",

        filepath = "...",

        checksum = "...",

        size = "...",

        imported = Sys.time()

    ),

    dataset = list(

        species = NULL,

        transcripts = 0,

        annotated = 0,

        annotation_rate = 0

    ),

    annotation = list(

        GO = 0,

        EC = 0,

        InterPro = 0

    )

)


