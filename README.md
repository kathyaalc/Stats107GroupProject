[README.md](https://github.com/user-attachments/files/35955568/README.md)
# STAT 107 Final Project: Sex Differences in SUD and MDE Across Age Groups

Team: Jacob Kim, Kaitlynn Kong, Kathya Alcauter

## Question
Does the male-female difference in past-year substance use disorder (SUD), major depressive episode (MDE), and co-occurring SUD and MDE depend on age group (12-17 vs. 18+)? Data: SAMHSA NSDUH 2022-2024 published estimates (NSDUH Short Report Vol. 1, No. 2, March 2026).

## Files
| File | Role |
|---|---|
| `00_requirements.R` | Installs/loads all packages (tidyverse, knitr, scales, rmarkdown) |
| `01_funct_Inference.R` | Functions: logit-scale SEs from CIs, z-tests, Holm, interaction test, rounding Monte Carlo, trend test |
| `02_funct_Plots.R` | Plot functions (bars, difference plot, odds-ratio forest, suicidality, income) |
| `data/nsduh_table1_sex.csv` | Report Table 1: SUD/MDE/co-occurring by sex and age |
| `data/nsduh_table5_suicidality.csv` | Report Table 5: suicidality among females by SUD/MDE status |
| `data/nsduh_table23_fpl.csv` | Report Tables 2-3: co-occurring SUD and MDE among females by income |
| `11_DataCleaning.Rmd` | Load, recode, validate; saves `12_DataSaving.RData` |
| `21_DataProcessing.Rmd` | Odds ratios, tests, overlap measures; saves `22_DataSaving.RData` |
| `31_DataVisualization.Rmd` | Preliminary visualizations (halfway version) |
| `41_Analysis.Rmd` | Robustness check and saves report figures |
| `FinalReport.Rmd` / `FinalReport.pdf` | Final report (code hidden) |

## Reproducing the results
1. Open the project folder in RStudio (so relative paths work).
2. Run `source("00_requirements.R")` once to install packages. Knitting to PDF needs LaTeX (`install.packages("tinytex"); tinytex::install_tinytex()`).
3. Knit, in this order: `11_DataCleaning.Rmd`, `21_DataProcessing.Rmd`, `41_Analysis.Rmd` (optional), then `FinalReport.Rmd`.
4. `31_DataVisualization.Rmd` can be knitted at any time after step 2's functions exist.

## Notes
All data were hand-transcribed from the published appendix tables; no respondent-level data are included.
