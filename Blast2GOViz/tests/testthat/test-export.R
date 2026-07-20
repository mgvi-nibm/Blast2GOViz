test_that("export_plot writes a file", {

    p <- ggplot2::ggplot(
        data.frame(x = 1:3, y = 1:3),
        ggplot2::aes(x, y)
    ) +
        ggplot2::geom_point()

    outfile <- tempfile(fileext = ".png")

    export_plot(p, outfile)

    expect_true(file.exists(outfile))
})
