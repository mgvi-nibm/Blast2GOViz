#' Calculate GO frequencies
#'
#' Calculate Gene Ontology frequencies from a GOAnnotation object.
#'
#' @param x A GOAnnotation object.
#' @param ... Additional arguments.
#' @param sort Logical; sort frequencies.
#'
#' @return A GOFrequency object.
#'
#' @export

annotation_frequency.GOAnnotation <- function(
    x,
    ...,
    sort = TRUE
) {

    .assert_go_annotation(x)

    freq <-

        x |>

        dplyr::count(

            GO,

            name = "Frequency"

        )

    if (sort) {

        freq <-

            dplyr::arrange(

                freq,

                dplyr::desc(Frequency)

            )

    }

    .new_go_frequency(

        freq,

        source = attr(x, "source")

    )

}

#' Print GO frequencies
#'
#' Print Gene Ontology frequencies from a GOAnnotation object.
#'
#' @param x A GOAnnotation object.
#' @param ... Additional arguments.
#'
#' @return A GOFrequency object.
#'
#' @export

print.GOFrequency <- function(x, ...) {


    cat("\n")

    cat("GO Frequency Table\n")

    cat("------------------\n")

    cat(sprintf(

        "GO Terms : %d\n",

        nrow(x)

    ))

    cat(sprintf(

        "Total Counts : %d\n",

        sum(x$Frequency)

    ))

    cat("\n")

    print(utils::head(x))

    invisible(x)

}

#' Summary GO frequencies
#'
#' Summary Gene Ontology frequencies from a GOAnnotation object.
#'
#' @param object A GOFrequency object.
#' @param ... Additional arguments.
#'
#' @return A GOFrequency object.
#'
#' @export

summary.GOFrequency <- function(object, ...) {

    list(

        n_terms = nrow(object),

        max = max(object$Frequency),

        min = min(object$Frequency),

        mean = mean(object$Frequency),

        median = stats::median(object$Frequency)

    )

}
