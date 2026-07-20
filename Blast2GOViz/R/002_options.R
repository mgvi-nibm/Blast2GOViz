.b2gv_defaults <- list(
    dpi = 300,
    width = 8,
    height = 6,
    base_size = 12,
    base_family = "sans",
    palette = "ontology"
)
############################################################
##
## Global package options
##
############################################################
#' Set Blast2GOViz global options
#'
#' @param ... Named options.
#'
#' @return Invisibly returns NULL.
#'
#' @export
b2gv_options <- function(...) {

    opts <- list(...)

    current <- getOption(
        "Blast2GOViz",
        .b2gv_defaults
    )

    options(
        Blast2GOViz = utils::modifyList(
            current,
            opts
        )
    )

    invisible(NULL)

}


############################################################
##
## Get one package option
##
############################################################

.b2gv_get_option <- function(name) {

    opts <- getOption(
        "Blast2GOViz",
        .b2gv_defaults
    )

    opts[[name]]

}

