############################################################
##
## Blast2GOViz
##
## Import Engine
##
############################################################
############################################################
##
## Supported annotation formats
##
############################################################

.SUPPORTED_FORMATS <- c(

    "csv",

    "tsv",

    "txt",

    "xlsx"

)
#' Guess annotation file format
#'
#' Guess the input annotation format from the filename extension.
#'
#' @param file Annotation filename.
#'
#' @return Character string.
#'
#' @export

guess_format <- function(file) {

    .file_exists(file)

    ext <- .file_extension(file)

    if (!ext %in% .SUPPORTED_FORMATS) {

        cli::cli_abort(c(

            "Unsupported annotation format.",

            "Supported formats are:" = paste(
                .SUPPORTED_FORMATS,
                collapse = ", "
            )

        ))

    }

    ext

}
.read_tsv <- function(file) {

    readr::read_tsv(

        file,

        show_col_types = FALSE,

        progress = FALSE

    )

}
.read_csv <- function(file) {

    readr::read_csv(

        file,

        show_col_types = FALSE,

        progress = FALSE

    )

}
.read_excel <- function(file) {

    readxl::read_excel(file)

}
.read_annotation <- function(file) {

    fmt <- guess_format(file)

    switch(

        fmt,

        csv = .read_csv(file),

        tsv = .read_tsv(file),

        txt = .read_tsv(file),

        xlsx = .read_excel(file)

    )

}
.normalize_columns <- function(df) {

    names(df) <- stringr::str_trim(names(df))

    names(df) <- stringr::str_replace_all(

        names(df),

        "[[:space:]]+",

        "_"

    )

    names(df) <- stringr::str_to_lower(names(df))

    names(df)

}
.validate_columns <- function(df) {

    required <- c(

        "sequence",

        "go"

    )

    missing <- setdiff(

        required,

        names(df)

    )

    if (length(missing) > 0) {

        cli::cli_abort(c(

            "Required columns are missing.",

            "Missing:" = paste(
                missing,
                collapse = ", "
            )

        ))

    }

    invisible(TRUE)

}
#' Read Blast2GO annotation
#'
#' Import Blast2GO annotation tables from CSV, TSV or Excel files.
#'
#' @param file Annotation filename.
#'
#' @return A Blast2GOAnnotation object.
#'
#' @export

read_annotation <- function(file) {

    .file_exists(file)

    df <- .read_annotation(file)

    df <- .normalize_columns(df)

    .validate_columns(df)

    .new_annotation(

        data = tibble::as_tibble(df),

        source = "Blast2GO",

        file = file,

        format = guess_format(file)

    )

}

