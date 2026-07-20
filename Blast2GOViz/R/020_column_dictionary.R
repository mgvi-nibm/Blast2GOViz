############################################################
##
## Blast2GOViz
##
## Standard Column Dictionary
##
############################################################
#-----------------------------------------------------------
# Standard column dictionary
#-----------------------------------------------------------

.COLUMN_DICTIONARY <- list(

    Sequence = c(

        "sequence",
        "sequenceid",
        "sequence_id",
        "gene",
        "geneid",
        "gene_id",
        "query",
        "queryid",
        "query_id",
        "protein",
        "proteinid",
        "protein_id",
        "transcript",
        "transcriptid",
        "transcript_id"

    ),

    GO = c(

        "go",
        "goid",
        "go_id",
        "goids",
        "go_ids",
        "goterm",
        "go_term",
        "goterms",
        "go_terms"

    ),

    Description = c(

        "description",
        "annotation",
        "function",
        "functional_description",
        "preferred_name",
        "product"

    ),

    KEGG = c(

        "kegg",
        "ko",
        "ko_id",
        "pathway"

    ),

    EC = c(

        "ec",
        "ecnumber",
        "enzyme",
        "enzyme_code"

    ),

    InterPro = c(

        "interpro",
        "ipr",
        "ipr_id"

    ),

    Species = c(

        "species",
        "organism"

    ),

    Length = c(

        "length",
        "aa_length",
        "protein_length"

    )

)
#-----------------------------------------------------------
# Return standardized column name
#-----------------------------------------------------------

.standard_column <- function(name) {

    n <- stringr::str_to_lower(name)

    n <- stringr::str_trim(n)

    n <- gsub(
        "[[:space:]]+",
        "_",
        n
    )

    for (std in names(.COLUMN_DICTIONARY)) {

        if (n %in% .COLUMN_DICTIONARY[[std]]) {

            return(std)

        }

    }

    name

}
.normalize_columns <- function(df) {

    names(df) <- vapply(

        names(df),

        .standard_column,

        character(1)

    )

    df

}
#' List Blast2GOViz standard columns
#'
#' Return the standard internal column names used by Blast2GOViz.
#'
#' @export

standard_columns <- function() {

    names(.COLUMN_DICTIONARY)

}
