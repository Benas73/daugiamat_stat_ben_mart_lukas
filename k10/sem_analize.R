library(dplyr)
library(readr)
library(nlme)
library(ggplot2)
library(latex2exp)


## Duomenų paruošimas
ess_raw <- read.csv("Duomenys/ESS10.csv", stringsAsFactors = FALSE)
gdp_raw <- read.csv("Duomenys/GDP.csv", stringsAsFactors = FALSE)
