library(testthat)
library(Blast2GOViz)

test_that(

"GO validator removes invalid IDs",

{

df <- tibble::tibble(

Sequence="Gene1",

GO=c(

"GO:0008150",

"GO0008150",

"GO:ABC"

)

)

df <- Blast2GOViz:::.remove_invalid_go(df)

expect_equal(

nrow(df),

1

)

}
)
