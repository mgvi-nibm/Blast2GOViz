###############################################################
##
## Blast2GOViz
##
## Script:
##     03_GO_engine.R
##
## Purpose:
##     Gene Ontology (GO) analysis engine
##
## Author:
##     Mohd Noor Mat Isa
##
## Version:
##     0.3.0
##
###############################################################

library(dplyr)
library(tidyr)
library(stringr)
library(tibble)

#--------------------------------------------------------------
# GO Summary
#--------------------------------------------------------------

summary_GO <- function(blast){

    stopifnot(inherits(blast, "Blast2GO"))

    go <- blast$go

    summary <- tibble(

        Total_GO = nrow(go),

        Unique_GO = n_distinct(go$GO_ID),

        BP = sum(go$Domain == "BP"),

        MF = sum(go$Domain == "MF"),

        CC = sum(go$Domain == "CC"),

        Annotated_Genes =
            n_distinct(go$SeqName)

    )

    return(summary)

}

count_GO <- function(blast){

    blast$go %>%

        count(

            GO_ID,

            GO_Name,

            sort=TRUE

        )

}

count_GO_domain <- function(blast){

    blast$go %>%

        count(Domain)

}

top_GO <- function(

    blast,

    domain=NULL,

    n=20

){

    go <- blast$go

    if(!is.null(domain))

        go <- filter(

            go,

            Domain==domain

        )

    go %>%

        count(

            GO_ID,

            GO_Name,

            sort=TRUE

        ) %>%

        slice_head(n=n)

}

filter_GO <- function(

    blast,

    keyword

){

    blast$go %>%

        filter(

            str_detect(

                GO_Name,

                regex(

                    keyword,

                    ignore_case=TRUE

                )

            )

        )

}

search_GO <- function(

    blast,

    go_id

){

    blast$go %>%

        filter(

            GO_ID==go_id

        )

}

compare_GO <- function(...){

    objects <- list(...)

    bind_rows(

        lapply(

            names(objects),

            function(x){

                count_GO(

                    objects[[x]]

                ) %>%

                mutate(

                    Species=x

                )

            }

        )

    )

}

export_GO <- function(

    blast,

    file="GO_summary.csv"

){

    readr::write_csv(

        count_GO(blast),

        file

    )

}

analyse_go <- function(blast){

    stopifnot(inherits(blast, "Blast2GO"))

    blast$statistics$go <- list(

        summary       = go_summary(blast),
        domain        = go_domain_summary(blast),
        frequency     = go_frequency(blast),
        top20         = top_go(blast, 20),
        singleton     = singleton_go(blast),
        rare          = rare_go(blast),
        common        = common_go(blast),
        go_per_gene   = go_per_gene(blast),
        genes_per_go  = genes_per_go(blast),
        richness      = go_richness(blast)

    )

    blast

}
go_frequency <- function(blast){

    blast$go %>%
        count(
            GO_ID,
            GO_Name,
            Domain,
            sort = TRUE
        )

}
go_domain_summary <- function(blast){

    blast$go %>%
        count(Domain) %>%
        mutate(
            Percent = round(
                100 * n / sum(n),
                2
            )
        )

}
go_per_gene <- function(blast){

    blast$go %>%
        count(
            SeqName,
            name = "GO_Count"
        )

}
genes_per_go <- function(blast){

    blast$go %>%
        count(
            GO_ID,
            GO_Name,
            name = "Gene_Count"
        )

}
top_go <- function(blast, n = 20){

    go_frequency(blast) %>%
        slice_head(n = n)

}
singleton_go <- function(blast){

    go_frequency(blast) %>%
        filter(n == 1)

}
common_go <- function(blast,
                      min_genes = 100){

    go_frequency(blast) %>%
        filter(n >= min_genes)

}
go_richness <- function(blast){

    x <- go_per_gene(blast)$GO_Count

    tibble(

        Mean = mean(x),

        Median = median(x),

        SD = sd(x),

        Min = min(x),

        Max = max(x)

    )

}
go_summary <- function(blast){

    tibble(

        Metric = c(
            "GO annotations",
            "Unique GO",
            "Annotated genes"
        ),

        Value = c(
            nrow(blast$go),
            dplyr::n_distinct(blast$go$GO_ID),
            dplyr::n_distinct(blast$go$SeqName)
        )

    )

}


