library(tidyverse)

# Load and preprocess
data_lc <- read.delim2("data/lightcurve/lightcurve.csv",
  header = TRUE, sep = ",", dec = "."
) |>
  mutate(
    across(c(FvFm, ETR, Y_II, qP, qN, NPQ), as.numeric),
    rETR = ETR,
    Site = as.factor(Site),
    Month = as.factor(Month)
  ) |>
  filter(PAR != 3210)

pigment <- read.delim2("data/pigment/pigment.csv",
                       header = TRUE, sep = ";", dec = ",")


