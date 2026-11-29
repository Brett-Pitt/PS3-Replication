getwd()
list.files()
list.files("data/raw")
getRversion()

packages <- c(
  "haven", "dplyr", "tidyr",
  "fixest", "ggplot2", "modelsummary"
)

missing_packages <- packages[
  !packages %in% installed.packages()[, "Package"]
]

if (length(missing_packages) > 0) {
  install.packages(
    missing_packages,
    repos = "https://cloud.r-project.org"
  )
}



# ==================================================
# Empirical Methods - Problem Set 3
# Replication of Hardy, Kagy and Song (2022)
# ==================================================

# Setup ------------------------------------------------

rm(list = ls())

library(haven)
library(dplyr)
library(tidyr)
library(fixest)
library(ggplot2)
library(modelsummary)


# Import raw data --------------------------------------

data_2018 <- read_dta("data/raw/2018_data.dta")
data_2019 <- read_dta("data/raw/2019_data.dta")

baseline <- read_dta("data/raw/baseline_data.dta")
contacts <- read_dta("data/raw/contacts_data.dta")


# Inspect raw data -------------------------------------

dim(data_2018)
dim(data_2019)
dim(baseline)
dim(contacts)

names(data_2018)
names(data_2019)

