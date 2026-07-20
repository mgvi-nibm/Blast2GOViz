theme_blast2goviz <- function(
    base_size = 12,
    base_family = "sans"
) {

    ggplot2::theme_bw(base_size = base_size,
                      base_family = base_family) +

        ggplot2::theme(

            panel.grid.major.y = ggplot2::element_blank(),

            panel.grid.minor = ggplot2::element_blank(),

            legend.position = "right",

            plot.title = ggplot2::element_text(
                face = "bold"
            ),

            axis.title = ggplot2::element_text(
                face = "bold"
            )
        )

}

