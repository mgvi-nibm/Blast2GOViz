############################################################
##
## Blast2GOViz
##
## GOAnnotation Class
##
############################################################
#-----------------------------------------------------------
# Internal GOAnnotation constructor
#-----------------------------------------------------------

.new_go_annotation <- function(
    data,
    source = "Blast2GO"
) {

    data <- tibble::as_tibble(data)

    attr(data, "source") <- source

    attr(data, "created") <- Sys.time()

    attr(data, "n_terms") <- nrow(data)

    attr(data, "n_sequences") <-

        dplyr::n_distinct(data$Sequence)

    class(data) <- c(

        "GOAnnotation",

        "FunctionalAnnotation",

        class(data)

    )

    data

}
#' @export

print.GOAnnotation <- function(x, ...) {

    cat("\n")

    cat("Blast2GOViz GO Annotation\n")

    cat("-------------------------\n")

    cat(sprintf(

        "GO Terms      : %d\n",

        attr(x, "n_terms")

    ))

    cat(sprintf(

        "Sequences     : %d\n",

        attr(x, "n_sequences")

    ))

    cat(sprintf(

        "Source        : %s\n",

        attr(x, "source")

    ))

    cat(sprintf(

        "Created       : %s\n",

        format(attr(x, "created"))

    ))

    cat("\n")

    invisible(x)

}
#' @export

summary.GOAnnotation <- function(object, ...) {

    cat("\n")

    cat("GO Annotation Summary\n")

    cat("---------------------\n")

    cat(sprintf(

        "Rows             : %d\n",

        nrow(object)

    ))

    cat(sprintf(

        "Unique GO IDs    : %d\n",

        dplyr::n_distinct(object$GO)

    ))

    cat(sprintf(

        "Sequences        : %d\n",

        dplyr::n_distinct(object$Sequence)

    ))

    cat(sprintf(

        "Average GO/Gene  : %.2f\n",

        nrow(object) /

            dplyr::n_distinct(object$Sequence)

    ))

    invisible(object)

}
#' @export

as.data.frame.GOAnnotation <- function(x, ...) {

    class(x) <- c(

        "tbl_df",

        "tbl",

        "data.frame"

    )

    x

}
.is_go_annotation <- function(x) {

    inherits(

        x,

        "GOAnnotation"

    )

}
.assert_go_annotation <- function(x) {

    if (!.is_go_annotation(x)) {

        cli::cli_abort(

            "Object is not a GOAnnotation."

        )

    }

}

