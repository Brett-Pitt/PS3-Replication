
# Problem Set 3 - Replication Report

University of Zurich  
Empirical Methods - HS 2026

## Replicated Paper

Hardy, M., Kagy, G., and Song, L. (2022).
Gotta Have Money to Make Money? Bargaining Behavior
and Financial Need of Microentrepreneurs.
American Economic Review: Insights, 4(1), 1-17.

Paper: https://doi.org/10.1257/aeri.20200723

Original replication package:
https://doi.org/10.3886/E136721V1

## Replication Scope

We replicate Table 1 (final price, columns 1-4)
and both panels of Figure 1 using R.

We also conduct three extensions:
- Alternative winsorization thresholds
- Logarithmic transformation of liquidity
- Heterogeneity by initial household liquidity

The randomized bargaining experiment is not replicated.

## Folder Structure

- `0_master.R`: Runs the entire analysis.
- `R/1_setup.R`: Installs and loads required packages.
- `R/2_data_cleaning.R`: Prepares the panel dataset.
- `R/3_replication.R`: Replicates Table 1.
- `R/4_figures.R`: Replicates Figure 1.
- `R/5_extension.R`: Performs the robustness checks.
- `data/raw/`: Contains the original data used.
- `output/`: Contains generated tables and figures.
  This folder is created automatically.

## How to Run

1. Download or clone this repository.
2. Open RStudio.
3. Set the repository folder as the working directory.
4. Run the following command:

```r
source("0_master.R")
```

All tables and figures are saved in the output folder.

## Data

The analysis uses 2018_data.dta and 2019_data.dta
from the original authors' replication package.

The final sample contains 458 observations from
229 firms observed in 2018 and 2019.

The original data files are not modified.

## Software and Packages

The analysis was conducted using R 4.5.2 on Windows 11.

| Package | Version |
|---|---|
| haven | 2.5.5 |
| dplyr | 1.2.1 |
| tidyr | 1.3.2 |
| fixest | 0.14.2 |
| ggplot2 | 4.0.4 |
| modelsummary | 2.6.0 |
