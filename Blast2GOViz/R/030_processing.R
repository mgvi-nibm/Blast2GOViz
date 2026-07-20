############################################################
##
## Blast2GOViz
##
## Annotation Processing
##
############################################################
.process_annotation <- function(df) {

    df <- .normalize_columns(df)

    df <- .remove_duplicate_columns(df)

    df <- .remove_empty_rows(df)

    df <- .standardize_types(df)

    .validate_columns(df)

    df

}
.remove_duplicate_columns <- function(df) {

    df[, !duplicated(names(df)), drop = FALSE]

}
.remove_empty_rows <- function(df) {

    df[rowSums(is.na(df)) < ncol(df), ]

}
.standardize_types <- function(df) {

    df[] <- lapply(df, as.character)

    tibble::as_tibble(df)

}
.validate_columns <- function(df) {

    required <- c(

        "Sequence",

        "GO"

    )

    missing <- setdiff(

        required,

        names(df)

    )

    if (length(missing) > 0) {

        cli::cli_abort(c(

            "Required columns missing.",

            "Missing columns:" = paste(
                missing,
                collapse = ", "
            )

        ))

    }

}
