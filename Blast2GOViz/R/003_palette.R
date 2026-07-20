############################################################
##
## Blast2GOViz
##
## Color Palettes
##
############################################################

# Default ontology colors
.ontology_palette <- c(
    BP = "#1F77B4",   # Blue
    MF = "#2CA02C",   # Green
    CC = "#FF7F0E"    # Orange
)

# Default continuous palette
.default_gradient <- c(
    "#F7FBFF",
    "#C6DBEF",
    "#6BAED6",
    "#2171B5",
    "#08306B"
)

#' Get Blast2GOViz palette
#'
#' @param palette Character string. Currently supports
#'   "ontology" and "gradient".
#'
#' @export
get_palette <- function(palette = "ontology") {

    switch(
        palette,

        ontology = .ontology_palette,

        gradient = .default_gradient,

        cli::cli_abort(
            "Unknown palette: {.val {palette}}"
        )
    )
}
