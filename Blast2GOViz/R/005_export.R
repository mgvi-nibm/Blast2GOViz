#' Export a plot
#'
#' Export a Blast2GOViz figure to disk.
#'
#' @param plot A ggplot object.
#' @param filename Output filename.
#' @param width Width in inches.
#' @param height Height in inches.
#' @param dpi Resolution.
#' @param device Graphics device.
#'
#' @return Invisibly returns the filename.
#'
#' @export

export_plot <- function(
    plot,
    filename,
    width = .b2gv_get_option("width"),
    height = .b2gv_get_option("height"),
    dpi = .b2gv_get_option("dpi"),
    device = NULL
) {

    if (!inherits(plot, "ggplot")) {

        cli::cli_abort(
            "{.arg plot} must be a ggplot object."
        )

    }

    ggplot2::ggsave(
        filename = filename,
        plot = plot,
        width = width,
        height = height,
        dpi = dpi,
        device = device,
        bg = "white"
    )

    invisible(filename)
    if (is.null(device)) {
        device <- .get_device(filename)
    }
}
.get_device <- function(filename) {

    ext <- tolower(tools::file_ext(filename))

    switch(
        ext,
        pdf = grDevices::pdf,
        png = "png",
        svg = svglite::svglite,
        tiff = "tiff",
        jpeg = "jpeg",
        jpg = "jpeg",
        cli::cli_abort(
            "Unsupported file extension: {.val {ext}}"
        )
    )
}

