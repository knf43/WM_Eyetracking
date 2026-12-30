# libraries
library(here)

# data from the two studies
source(here("scripts", "01_prepare_data.R"))

# page
rmarkdown::render(here("index.Rmd"))
