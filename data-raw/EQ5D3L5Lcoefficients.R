library(tidyverse)

Lookup3L_to_5L <- read.csv("data-raw/EQ5Dmap_table3.csv")

usethis::use_data(Lookup3L_to_5L, overwrite=TRUE)

Lookup5L_to_3L <- read.csv("data-raw/EQ5Dmap_table5.csv")

usethis::use_data(Lookup5L_to_3L, overwrite=TRUE)
