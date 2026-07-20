############################################################
##
## Blast2GOViz
##
## Summary Methods
##
############################################################

#' @export

summarize_annotation.GOAnnotation <- function(x, ...) {

    ontology_counts <- NULL
    if ("Ontology" %in% names(x)) {
        ontology_counts <- table(x$Ontology)
    }

    list(
        n_rows        = nrow(x),
        n_sequences   = dplyr::n_distinct(x$Sequence),
        n_go_terms    = dplyr::n_distinct(x$GO),
        avg_go_per_sequence = nrow(x) / dplyr::n_distinct(x$Sequence),
        ontology_counts = ontology_counts
    )
}
