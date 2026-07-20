.new_go_frequency <- function(data,
                              ontology = NULL,
                              source = NULL) {

    data <- tibble::as_tibble(data)

    attr(data, "ontology") <- ontology

    attr(data, "source") <- source

    attr(data, "created") <- Sys.time()

    class(data) <- c(
        "GOFrequency",
        "FunctionalAnnotation",
        class(data)
    )

    data
}

