###############################################################
##
## Print Blast2GO object
##
###############################################################

print.Blast2GO <- function(x, ...){

    cat("\n")

    cat("Blast2GOViz Object\n")
    cat("------------------\n")

    cat("File          :", x$metadata$filename,"\n")
    cat("Imported      :", x$metadata$imported,"\n")
    cat("Transcripts   :", x$metadata$n_transcripts,"\n")
    cat("Columns       :", x$metadata$n_columns,"\n")

    invisible(x)

}
