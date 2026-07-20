prepare_plot_data <- function(
    x,
    top = 20,
    sort = TRUE,
    decreasing = TRUE
) {
    UseMethod("prepare_plot_data")
}
#' @export

prepare_plot_data.GOFrequency <- function(
    x,
    top = 20,
    sort = TRUE,
    decreasing = TRUE
) {

    .assert_go_frequency(x)

    df <- tibble::as_tibble(x)

    if (sort) {

        if (decreasing) {

            df <- dplyr::arrange(df, dplyr::desc(Frequency))

        } else {

            df <- dplyr::arrange(df, Frequency)

        }

    }

    if (!is.null(top)) {

        df <- dplyr::slice_head(df, n = top)

    }

    df
}

