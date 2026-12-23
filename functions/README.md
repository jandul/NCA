# R functions for the book's scripts

Helper functions used by the R scripts in the [`script`](../script) folder, for example *R scripts Appendix_Demonstration NCA with PLS-SEM using R.R*.

## How to use them
The scripts load each function with `source("file name.R")`. Download the functions you need and put them in the same folder as the script (your R working directory) before you run it.

## The functions

| File | What it does |
| --- | --- |
| `estimate_sem_model_TAM.R` | Estimates the SEM model for the TAM example |
| `get_indicator_data_TAM.R` | Gets the indicator data of the TAM example |
| `get_significance_sem.R` | Tests the significance of the SEM predictors (bootstrap) |
| `unstandardize.R` | Makes a dataset with the unstandardized latent variables from a SEMinR PLS model |
| `get_outliers.R` | Finds outliers for each condition |
| `nca_robustness_checks.R` | Runs the NCA robustness checks |
| `get_bottleneck_cases.R` | Number and percentage of bottleneck cases per condition |
| `get_single_bottleneck_cases.R` | Number of single bottleneck cases per condition |
| `get_ipma_df.R` | Makes the IPMA dataset (importance and performance) |
| `get_ipma_plot.R` | Draws the IPMA plot |
| `get_cipma_df.R` | Makes the cIPMA dataset (importance, performance and bottlenecks) |
| `get_cipma_plot.R` | Draws the cIPMA plot |
| `get_bipma_df.R` | Makes the BIPMA dataset (importance, performance and single bottlenecks) |
| `get_bipma_plot.R` | Draws the BIPMA plot |

When you change a function, keep its file name: the scripts load it by name.
