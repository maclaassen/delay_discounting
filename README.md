# Feeling richer makes low-income people less impulsive: data and analysis code

Maria Almudena Claassen, Olivier Corneille and Olivier Klein

This repository contains the data, analysis scripts and scoring sheets for the three experiments (Exp. 1–3) reported in the paper. The pre-registration of Exp. 3 is at https://osf.io/k7mwr.

## Folder structure

```
README.md
DD1/                              Exp. 1 (N = 203 recruited, 193 analysed)
  DD1_RAW_shared.sav              raw Qualtrics data
  DD1_clean_raw_to_MIN.R          raw data -> analysis file
  DD1_MIN.sav                     analysis file
  DD1_Main_Analyses.Rmd           analyses of Exp. 1
DD2/                              Exp. 2 (N = 307 recruited, 283 analysed)
  DD2_RAW_shared.sav
  DD2_clean_raw_to_MIN.R
  DD2_MIN.sav
  DD2_Main_Analyses.Rmd
DD3/                              Exp. 3 (N = 410 recruited, 364 analysed)
  DD3_RAW_shared.sav
  DD3_clean_raw_to_MIN.R
  DD3_MIN.sav
  DD3_Main_Analyses.Rmd           analyses of Exp. 3 and the internal meta-analysis of Exp. 1-3
Scoring_sheets/
  MCQ_27item_scoring_sheet_empty.xlsx
  FCQ_27item_scoring_sheet_empty.xlsx
```

## How to reproduce the results

1. Install R (version 4.5 was used) and the packages listed below.
2. Knit `DD1/DD1_Main_Analyses.Rmd`, then `DD2/DD2_Main_Analyses.Rmd`, then `DD3/DD3_Main_Analyses.Rmd`. Keep the folder structure: the meta-analysis at the end of the Exp. 3 file reads the long data sets that the Exp. 1 and Exp. 2 files save (`DD1/DD1L.RData`, `DD2/DD2L.RData`).
3. Each file writes its output to its own folder: the knitted `.html` file, the tables (`tables/*.csv`), the figures (`plot_model_posthoc.png`; for Exp. 3 also `forest_meta.png`) and the wide and long data sets (`DDxW.RData`, `DDxL.RData`).

The analysis files start from `DDx_MIN.sav`. To rebuild these files from the raw data, run `DDx_clean_raw_to_MIN.R` in the same folder. It writes `DDx_MIN_rebuilt.sav`, which contains the same variables and values as `DDx_MIN.sav` (with `reproduce_original <- TRUE`, the default).

### Where to find the results of the paper

| Paper | File | Section |
|---|---|---|
| Table 1 | each `DDx_Main_Analyses` | Descriptives |
| Table 2 | each `DDx_Main_Analyses` | F-tests (Table 2) |
| Figures 2, 3, 5 | `DD1`, `DD2`, `DD3_Main_Analyses` | Figure (paper) |
| Figure 6, internal meta-analysis | `DD3_Main_Analyses` | Internal meta-analysis of Exp. 1-3 |
| Tables S1, S4, S7 (coefficients) | `DD1`, `DD2`, `DD3_Main_Analyses` | Table S1 / S4 / S7 |
| Tables S2, S5, S8 (balance checks) | `DD1`, `DD2`, `DD3_Main_Analyses` | Balance check |
| Tables S3, S6, S9 (correlations) | `DD1`, `DD2`, `DD3_Main_Analyses` | Correlations |
| Table S10 (robustness checks) | each `DDx_Main_Analyses` | Robustness checks, Summary |
| Table S11 (reward type and order, Exp. 3) | `DD3_Main_Analyses` | Follow-up of the significant three-way interactions |
| Believability of the feedback (SOM, Exp. 2) | `DD2_Main_Analyses` | Believability of the feedback |

### R packages

Analyses: `foreign`, `dplyr`, `janitor`, `psych`, `lme4`, `lmerTest`, `emmeans`, `MuMIn`, `Hmisc`, `ggplot2`, `cowplot`, `metafor` (Exp. 3), and `drygatebrewer` for the colour palettes (`remotes::install_github("maclaassen/drygatebrewer")`).
Raw data -> analysis file: `haven`.
`rstudioapi` is optional; it sets the working directory when the scripts are run line by line in RStudio.

## Data

All files are SPSS files (`.sav`) with variable and value labels. Prolific IDs, IP addresses, locations, exact dates and times and all free-text answers (manipulation essays, guesses of the study aim, comments) were removed before sharing. Participant numbers (`Subject` in Exp. 1 and 2, `pp` in Exp. 3) are the same in the raw and the analysis files.

### Raw data (`DDx_RAW_shared.sav`)

One row per recruited participant, one column per Qualtrics question; question texts are stored as variable labels. The delay discounting tasks are `MD1`–`MD27` (money) and `FD1`–`FD27` (food), coded 1 = smaller immediate reward, 2 = larger delayed reward.

### Analysis files (`DDx_MIN.sav`)

One row per recruited participant. The main variables:

| Variable | Description |
|---|---|
| `Subject` / `pp` | participant number |
| `condition` (Exp. 1), `Condition` (Exp. 2, 3) | relative income condition: Exp. 1 0 = poorer, 1 = richer; Exp. 2 1 = poorer, 2 = similar, 3 = richer; Exp. 3 1 = poorer, 2 = control, 3 = richer |
| `Income` | yearly pre-tax household income ($) |
| `Income_contr` | personal income: household income divided by the modified OECD equivalence scale (1 + 0.5 per further adult + 0.3 per child) |
| `logincome` | log10 of personal income (used in the analyses, mean-centred) |
| `DD_small_k`, `DD_medium_k`, `DD_large_k` | discounting rate *k* for small, medium and large money rewards (Monetary Choice Questionnaire) |
| `FD_small_k`, `FD_medium_k`, `FD_large_k` | the same for food rewards (Food Choice Questionnaire) |
| `DD_geomean`, `FD_geomean` (Exp. 3: `..._geomean_k`) | geometric mean of the three *k* values |
| `LN_DD_small` … `LN_FD_large`, `LN_DD_overall`, `LN_FD_overall` (Exp. 3: `LN_.._geomean`) | natural log of the *k* values (used in the analyses) |
| `Order` (Exp. 1, 2), `ordercent` (Exp. 3) | order of the tasks: money first or food first |
| `Age`, `Gender`, `BMI`, `Hunger`, `Education`, `Ethnicity` | covariates and demographics (Hunger: 1–7 in Exp. 1, 1–10 in Exp. 2 and 3) |
| `relative_depr` (Exp. 1) | manipulation check: personal relative deprivation (sum of 4 items) |
| `SubjSES_USE` (Exp. 3) | manipulation check: subjective social status (MacArthur ladder, 1–10) |
| `Feedback_believability`, `Feedback_surprise` (Exp. 2) | ratings of the income feedback (1–10) |
| `Total_Control_R`, `Total_SSC`, `Total_Anxiety`, `Total_ChildSES` (Exp. 2) | perceived financial control, self-control, social anxiety and childhood SES (sum scores; not analysed in the paper) |
| `filter`, `filter_including_income_outliers` (Exp. 3), `filter_out`, `outliers` | exclusions (see below) |
| `filter_MAD` | 1 = analysed: not excluded and log10 personal income within 3 median absolute deviations of the median (Leys et al., 2013) |

### Exclusions

Participants were excluded for the reasons described in the Method sections of the paper (Exp. 3: pre-registered criteria). `filter_out` (Exp. 2, 3) and `outliers` (Exp. 1) give the reason as a value label; the participants concerned are listed in `DDx_clean_raw_to_MIN.R`. Income outliers and participants with an income of 0 were then removed with the MAD criterion (`filter_MAD`).

## Scoring of the delay discounting tasks

The discounting rates *k* were obtained with the 27-item MCQ scoring sheet of Kaplan et al. (2014) and the FCQ scoring sheet of Hendrickson et al. (2015), following Kirby et al. (1999) and Kirby and Petry (2004). The cleaning scripts compute the same *k* values in R. `Scoring_sheets/` contains empty copies of both sheets:

- `MCQ_27item_scoring_sheet_empty.xlsx`: enter participant identifiers in row 3 and the choices in rows 4–30 of the sheet "Enter Data Here" (0 = smaller immediate reward, 1 = larger delayed reward). The *k* values appear in rows 32–36.
- `FCQ_27item_scoring_sheet_empty.xlsx`: enter one participant per row from row 9 of the sheet "Example FCQ" (participant identifier in column B), with the choices under the item numbers in row 2 of each block (large, medium, small rewards; 0 = smaller immediate reward, 1 = larger delayed reward). The *k* estimates appear in columns AK, BU and DF, and the geometric mean in column DH.

## References

Hendrickson, K. L., Rasmussen, E. B., & Lawyer, S. R. (2015). Measurement and validation of measures for impulsive food choice across obese and healthy-weight individuals. *Appetite, 90*, 254–263. https://doi.org/10.1016/j.appet.2015.03.015

Kaplan, B. A., Lemley, S. M., Reed, D. D., & Jarmolowicz, D. P. (2014). *21- and 27-item Monetary Choice Questionnaire automated scorers* [Computer software]. Center for Applied Neuroeconomics, University of Kansas. https://hdl.handle.net/1808/15424

Kirby, K. N., & Petry, N. M. (2004). Heroin and cocaine abusers have higher discount rates for delayed rewards than alcoholics or non-drug-using controls. *Addiction, 99*(4), 461–471. https://doi.org/10.1111/j.1360-0443.2003.00669.x

Kirby, K. N., Petry, N. M., & Bickel, W. K. (1999). Heroin addicts have higher discount rates for delayed rewards than non-drug-using controls. *Journal of Experimental Psychology: General, 128*(1), 78–87. https://doi.org/10.1037/0096-3445.128.1.78

Leys, C., Ley, C., Klein, O., Bernard, P., & Licata, L. (2013). Detecting outliers: Do not use standard deviation around the mean, use absolute deviation around the median. *Journal of Experimental Social Psychology, 49*(4), 764–766. https://doi.org/10.1016/j.jesp.2013.03.013
