test_that("GO terms are split correctly", {

    df <- tibble::tibble(

        Sequence = c("Gene1", "Gene2"),

        GO = c(
            "GO:0008150;GO:0003674",
            "GO:0005575"
        )

    )

    obj <- .new_annotation(df)

    go <- .parse_go(obj)

    expect_equal(nrow(go), 3)

})

