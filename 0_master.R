# ==================================================
# 00 - Master Script
# ==================================================

# Clear environment
rm(list = ls())

# Create output folder
dir.create("output", showWarnings = FALSE)

# Run replication
source("R/1_setup.R")
source("R/2_data_cleaning.R")
source("R/3_replication.R")
source("R/4_figures.R")
source("R/5_extension.R")

# Display software and package versions
sessionInfo()


