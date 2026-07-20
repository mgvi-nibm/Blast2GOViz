############################################################
##
## Blast2GOViz
##
## Blast2GOAnnotation S3 Class
##
############################################################
#-----------------------------------------------------------
# Internal constructor
#-----------------------------------------------------------

.new_annotation <- function(
    data,
    source = "Blast2GO",
    file = NA_character_,
    format = NA_character_
) {

    data <- tibble::as_tibble(data)

    attr(data, "source") <- source

    attr(data, "file") <- normalizePath(
        file,
        winslash = "/",
        mustWork = FALSE
    )

    attr(data, "format") <- format

    attr(data, "import_time") <- Sys.time()

    attr(data, "version") <- as.character(utils::packageVersion("Blast2GOViz"))

    class(data) <- c(
        "Blast2GOAnnotation",
        class(data)
    )

    data

}
#' @export

print.Blast2GOAnnotation <- function(x, ...) {

    cat("\n")

    cat("Blast2GOViz Annotation\n")

    cat("----------------------\n")

    cat(sprintf(
        "Source      : %s\n",
        attr(x, "source")
    ))

    cat(sprintf(
        "File        : %s\n",
        basename(attr(x, "file"))
    ))

    cat(sprintf(
        "Format      : %s\n",
        attr(x, "format")
    ))

    cat(sprintf(
        "Rows        : %d\n",
        nrow(x)
    ))

    cat(sprintf(
        "Columns     : %d\n",
        ncol(x)
    ))

    cat(sprintf(
        "Imported    : %s\n",
        format(attr(x, "import_time"))
    ))

    cat(sprintf(
        "Version     : %s\n",
        attr(x, "version")
    ))

    cat("\n")

    invisible(x)

}
#' @export

summary.Blast2GOAnnotation <- function(object, ...) {

    cat("\n")

    cat("Blast2GOViz Annotation Summary\n")

    cat("------------------------------\n")

    cat(sprintf(
        "Sequences : %d\n",
        nrow(object)
    ))

    cat(sprintf(
        "Variables : %d\n",
        ncol(object)
    ))

    cat("\n")

    cat("Columns\n")

    print(names(object))

    invisible(object)

}
#' @export

as.data.frame.Blast2GOAnnotation <- function(x, ...) {

    class(x) <- c(
        "tbl_df",
        "tbl",
        "data.frame"
    )

    x

}
#' Convert Blast2GOAnnotation to tibble
#'
#' @param x A Blast2GOAnnotation object.
#' 
#' @param ... Additional arguments (currently unused).
#'
#' @return A tibble.
#'
#' @export

as_tibble.Blast2GOAnnotation <- function(x, ...) {

    tibble::as_tibble(
        as.data.frame(x)
    )

}
#' @export

dim.Blast2GOAnnotation <- function(x) {

    NextMethod()

}
#' Number of rows
#'
#' @param x A Blast2GOAnnotation object.
#'
#' @return Integer.
#'
#' @export

nrow.Blast2GOAnnotation <- function(x) {

    NextMethod()

}

#' Number of columns
#'
#' @param x A Blast2GOAnnotation object.
#'
#' @return Integer.
#'
#' @export

ncol.Blast2GOAnnotation <- function(x) {

    NextMethod()

}
#-----------------------------------------------------------
# Check annotation class
#-----------------------------------------------------------

.is_annotation <- function(x) {

    inherits(
        x,
        "Blast2GOAnnotation"
    )

}
#-----------------------------------------------------------
# Ensure annotation object
#-----------------------------------------------------------

.assert_annotation <- function(x) {

    if (!.is_annotation(x)) {

        cli::cli_abort(
            "Object is not a Blast2GOAnnotation."
        )

    }

}

