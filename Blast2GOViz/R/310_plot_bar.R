#' GO Bar Plot
#'
#' @param x GOFrequency object
#' @param top Number of GO terms to display
#'
#' @export

plot_bar.GOFrequency <- function(
    x,
    top = 20
) {

    df <- prepare_plot_data(
        x,
        top = top
    )

    ggplot2::ggplot(

        df,

        ggplot2::aes(

            x = stats::reorder(GO, Frequency),

            y = Frequency

        )

    ) +

        ggplot2::geom_col() +

        ggplot2::coord_flip() +

        ggplot2::labs(

            x = "GO Term",

            y = "Frequency",

            title = "Top Gene Ontology Terms"

        ) +

        theme_blast2goviz()

}

