############################################################
##
## Blast2GOViz
##
## Gene Ontology Parser
##
############################################################

#-----------------------------------------------------------
# Parse GO annotation table
#-----------------------------------------------------------

.parse_go <- function(annotation) {

    .assert_annotation(annotation)

    if (!"GO" %in% names(annotation)) {

        cli::cli_abort(
            "Column {.field GO} was not found."
        )

    }

    go_tbl <- annotation |>
        dplyr::select(
            dplyr::any_of(c(
                "Sequence",
                "GO",
                "Description"
            ))
        )

    go_tbl <- .split_go(go_tbl)

    go_tbl <- .trim_go(go_tbl)

    go_tbl <- .remove_empty_go(go_tbl)

    tibble::as_tibble(go_tbl)

}

#-----------------------------------------------------------
# Split GO terms into long format
#-----------------------------------------------------------

.split_go <- function(df) {

    tidyr::separate_longer_delim(
        data = df,
        cols = "GO",
        delim = ";"
    )

}

#-----------------------------------------------------------
# Trim GO identifiers
#-----------------------------------------------------------

.trim_go <- function(df) {

    df$GO <- stringr::str_trim(df$GO)

    df

}

#-----------------------------------------------------------
# Remove empty GO entries
#-----------------------------------------------------------

.remove_empty_go <- function(df) {

    dplyr::filter(

        df,

        !is.na(GO),

        GO != ""

    )

}
