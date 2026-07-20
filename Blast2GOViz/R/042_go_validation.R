############################################################
##
## Blast2GOViz
##
## Gene Ontology Validation
##
############################################################
#-----------------------------------------------------------
# Check GO identifier
#-----------------------------------------------------------

.is_valid_go <- function(go) {

    grepl(

        .GO_PATTERN,

        go,

        #perl = TRUE,

        ignore.case = FALSE

    )

}
.remove_invalid_go <- function(df) {

    dplyr::filter(

        df,

        .is_valid_go(GO)

    )

}
.find_invalid_go <- function(df) {

    dplyr::filter(

        df,

        !.is_valid_go(GO)

    )

}
.count_invalid_go <- function(df) {

    sum(

        !.is_valid_go(df$GO)

    )

}
.validate_go <- function(df) {

    n_invalid <- .count_invalid_go(df)

    if (n_invalid > 0) {

        cli::cli_warn(c(

            "Found invalid GO identifiers.",

            "Removed" = n_invalid

        ))

    }

    df <- .remove_invalid_go(df)

    df

}
.report_invalid_go <- function(df) {

    tibble::tibble(

        GO=df$GO,

        Valid=.is_valid_go(df$GO)

    )

}

