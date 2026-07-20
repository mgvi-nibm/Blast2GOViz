############################################################
##
## Blast2GOViz
##
## Gene Ontology Annotation API
##
############################################################


#' Parse Gene Ontology annotation
#'
#' Convert Gene Ontology annotations contained in a
#' Blast2GOAnnotation object into a normalized GOAnnotation
#' object suitable for downstream analysis.
#'
#' @param annotation A Blast2GOAnnotation object.
#'
#' @param remove_duplicates Logical.
#' Remove duplicated Sequence–GO pairs.
#'
#' @param remove_invalid Logical.
#' Remove malformed GO identifiers.
#'
#' @return
#' A GOAnnotation object.
#'
#' @examples
#'
#' \dontrun{
#'
#' anno <- read_annotation("annotation.tsv")
#'
#' go <- parse_go(anno)
#'
#' }
#'
#' @export

parse_go <- function(
    annotation,
    remove_duplicates = TRUE,
    remove_invalid = TRUE
) {

    .assert_annotation(annotation)

    go <- .parse_go(annotation)

    if (remove_invalid) {

        go <- .validate_go(go)

    }

    if (remove_duplicates) {

        go <- dplyr::distinct(go)

    }

    .new_go_annotation(
        go,
        source = attr(annotation, "source")
    )

}

