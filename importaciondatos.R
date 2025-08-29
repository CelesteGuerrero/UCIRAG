
library(readr)
library(tidyverse)

notti <- read_csv2("scripts/notti.csv",locale = locale(encoding = "latin1"))

notti <- notti %>% mutate( GRUPO_ETARIO= case_when( EDAD_UC_IRAG == "0 a 2 Meses" | EDAD_UC_IRAG == "3 a 5 Meses" ~ "Menor a 6 Meses",
                                                    EDAD_UC_IRAG == "6 a 11 Meses"| EDAD_UC_IRAG == "12 a 23 Meses" ~ "6 a 23 Meses ",
                                                    TRUE ~ EDAD_UC_IRAG ))

