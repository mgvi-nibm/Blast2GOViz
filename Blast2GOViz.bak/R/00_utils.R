###############################################################
##
## Blast2GOViz
##
## Script:
##     00_utils.R
##
## Purpose:
##     Internal helper functions used throughout Blast2GOViz
##
## Author:
##     Mohd Noor Mat Isa
##
## Version:
##     0.1.0
##
###############################################################

library(stringr)
library(purrr)
library(tibble)

#--------------------------------------------------------------
# Return default value if x is NULL
#--------------------------------------------------------------

`%||%` <- function(x, y){

    if(is.null(x)) y else x

}

trim_vector <- function(x){

    x |>
        str_trim() |>
        na_if("")

}

split_semicolon <- function(x){

    if(is.na(x) || x == "")
        return(character())

    str_split(
        x,
        ";",
        simplify = FALSE
    )[[1]] |>
        str_trim()

}

safe_pair <- function(ids, names){

    n <- min(
        length(ids),
        length(names)
    )

    tibble(

        id = ids[1:n],

        name = names[1:n]

    )

}

extract_domain <- function(go){

    case_when(

        str_starts(go,"P:") ~ "BP",

        str_starts(go,"F:") ~ "MF",

        str_starts(go,"C:") ~ "CC",

        TRUE ~ NA_character_

    )

}

clean_go_id <- function(go){

    str_remove(
        go,
        "^[PFC]:"
    )

}

ec_class <- function(ec){

    cls <- str_extract(
        ec,
        "^[0-9]"
    )

    recode(

        cls,

        "1"="Oxidoreductase",

        "2"="Transferase",

        "3"="Hydrolase",

        "4"="Lyase",

        "5"="Isomerase",

        "6"="Ligase",

        "7"="Translocase",

        .default = "Unknown"

    )

}

timestamp <- function(){

    format(

        Sys.time(),

        "%Y-%m-%d %H:%M:%S"

    )

}

log_message <- function(

    blast,

    message

){

    blast$log <- c(

        blast$log,

        paste0(

            "[",

            timestamp(),

            "] ",

            message

        )

    )

    blast

}


