###############################################################
##
## Blast2GOViz
##
## Script:
##     07_statistics.R
##
## Purpose:
##     Calculate and cache annotation statistics.
##
## Author:
##     Mohd Noor Mat Isa
##
## Version:
##     0.6.0
##
###############################################################

library(dplyr)
library(tibble)
library(purrr)

calculate_statistics <- function(blast){

    stopifnot(inherits(blast,"Blast2GO"))

    blast$statistics <- list(

        general = calculate_general_statistics(blast),

        go = calculate_go_statistics(blast),

        ec = calculate_ec_statistics(blast),

        interpro = calculate_interpro_statistics(blast)

    )

    blast

}
calculate_general_statistics <- function(blast){

    tibble(

        Metric = c(

            "Total transcripts",

            "Annotated transcripts",

            "Annotation rate (%)",

            "GO annotations",

            "EC annotations",

            "InterPro annotations"

        ),

        Value = c(

            nrow(blast$genes),

            sum(blast$genes$Has_GO),

            round(

                100*

                sum(blast$genes$Has_GO)/

                nrow(blast$genes),

                2

            ),

            nrow(blast$go),

            nrow(blast$ec),

            nrow(blast$interpro)

        )

    )

}
calculate_go_statistics <- function(blast){

    list(

        domain = blast$go %>%

            count(

                Domain,

                sort = TRUE

            ),

        top20 = blast$go %>%

            count(

                GO_ID,

                GO_Name,

                sort = TRUE

            ) %>%

            slice_head(n=20),

        unique =

            n_distinct(

                blast$go$GO_ID

            )

    )

}
calculate_ec_statistics <- function(blast){

    list(

        class = blast$ec %>%

            count(

                EC_Class,

                sort = TRUE

            ),

        top20 = blast$ec %>%

            count(

                EC,

                Enzyme_Name,

                sort = TRUE

            ) %>%

            slice_head(n=20),

        unique =

            n_distinct(

                blast$ec$EC

            )

    )

}
calculate_interpro_statistics <- function(blast){

    list(

        top20 = blast$interpro %>%

            count(

                InterPro_ID,

                sort = TRUE

            ) %>%

            slice_head(n=20),

        unique =

            n_distinct(

                blast$interpro$InterPro_ID

            )

    )

}
summary_statistics <- function(blast){

    cat("\n")

    cat("=================================\n")

    cat("Blast2GOViz Statistics\n")

    cat("=================================\n\n")

    print(

        blast$statistics$general

    )

}

