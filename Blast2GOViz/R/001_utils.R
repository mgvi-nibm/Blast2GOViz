############################################################
##
## Blast2GOViz
## Utility Functions
##
############################################################


##############################
## File Utilities
##############################
#-----------------------------------------------------------
# Check whether an input file exists
#-----------------------------------------------------------

.file_exists <- function(file) {

    if (missing(file) || is.null(file) || file == "") {

        cli::cli_abort(
            c(
                "!" = "No input file was provided."
            )
        )

    }

    if (!file.exists(file)) {

        cli::cli_abort(
            c(
                "!" = "Input file does not exist.",
                "i" = file
            )
        )

    }

    invisible(TRUE)

}
#-----------------------------------------------------------
# Return lowercase file extension
#-----------------------------------------------------------

.file_extension <- function(file) {

    tolower(tools::file_ext(file))

}
#-----------------------------------------------------------
# Return file size in bytes
#-----------------------------------------------------------

.file_size <- function(file) {

    file.info(file)$size

}


##############################
## Directory Utilities
##############################
#-----------------------------------------------------------
# Create directory if necessary
#-----------------------------------------------------------

.create_directory <- function(path) {

    if (!dir.exists(path)) {

        dir.create(
            path,
            recursive = TRUE,
            showWarnings = FALSE
        )

    }

    invisible(path)

}


##############################
## Validation Utilities
##############################
#-----------------------------------------------------------
# Test whether an object is empty
#-----------------------------------------------------------

.is_empty <- function(x) {

    is.null(x) ||
        length(x) == 0 ||
        all(is.na(x))

}
#-----------------------------------------------------------
# Ensure object is a data.frame
#-----------------------------------------------------------

.assert_dataframe <- function(x) {

    if (!inherits(x, "data.frame")) {

        cli::cli_abort(
            c(
                "!" = "Object must be a data frame."
            )
        )

    }

    invisible(TRUE)

}


##############################
## String Utilities
##############################
#-----------------------------------------------------------
# Remove leading and trailing spaces
#-----------------------------------------------------------

.trim_string <- function(x) {

    stringr::str_trim(x)

}
#-----------------------------------------------------------
# Convert to lowercase
#-----------------------------------------------------------

.to_lower <- function(x) {

    stringr::str_to_lower(x)

}


##############################
## Metadata Utilities
##############################
#-----------------------------------------------------------
# Current timestamp
#-----------------------------------------------------------

.timestamp <- function() {

    format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S"
    )

}
#-----------------------------------------------------------
# Blast2GOViz version
#-----------------------------------------------------------

.package_version <- function() {

    utils::packageVersion("Blast2GOViz")

}


##############################
## Object Utilities
##############################
#-----------------------------------------------------------
# Construct Blast2GOAnnotation object
#-----------------------------------------------------------

.new_annotation <- function(
    data,
    source,
    file,
    format
) {

    attr(data, "source") <- source

    attr(data, "file") <- normalizePath(
        file,
        winslash = "/",
        mustWork = FALSE
    )

    attr(data, "format") <- format

    attr(data, "import_time") <- Sys.time()

    class(data) <- c(
        "Blast2GOAnnotation",
        class(data)
    )

    data

}
#################
# Logging Helper
################
.log_info <- function(...) {

    cli::cli_inform(...)

}

