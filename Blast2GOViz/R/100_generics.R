############################################################
##
## Blast2GOViz
##
## Generic Functions
##
############################################################

#-----------------------------------------------------------
# Summary
#-----------------------------------------------------------

#' Summarize annotation
#'
#' Generic summary function for functional annotation objects.
#'
#' @param x A functional annotation object.
#' @param ... Additional arguments.
#'
#' @export

summarize_annotation <- function(x, ...) {
    UseMethod("summarize_annotation")
}

#-----------------------------------------------------------
# Frequency
#-----------------------------------------------------------

#' Calculate annotation frequencies
#'
#' @param x Functional annotation object.
#' @param ... Additional arguments passed to S3 methods.
#'
#' @export

annotation_frequency <- function(x, ...) {
    UseMethod("annotation_frequency")
}

#-----------------------------------------------------------
# Plot
#-----------------------------------------------------------

#' Plot annotation
#'
#' @param x Functional annotation object.
#' @param ... Additional arguments passed to S3 methods.
#'
#' @export

plot_annotation <- function(x, ...) {
    UseMethod("plot_annotation")
}

#-----------------------------------------------------------
# Export
#-----------------------------------------------------------

#' Export annotation
#'
#' @param x Functional annotation object.
#' @param ... Additional arguments passed to S3 methods.
#'
#' @export

export_annotation <- function(x, ...) {
    UseMethod("export_annotation")
}

