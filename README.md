# Predict-R study: R code and aggregated results

This repository goes with the article:

> **Digital self-assessment of chronic kidney disease risk versus GP-recorded screening: cross-sectional study** (2026)

Predict-R is a digital questionnaire that patients can complete on their own before the consultation. It classifies their risk of chronic kidney disease (CKD) as green, orange or red. The study took place in a French primary care centre in May 2026 and compared this classification with the GP record of 130 patients. Main result: of the 52 patients classified as at risk (orange or red), 34 (65.4%, 95% CI 51.8 to 76.8) had neither complete screening nor nephrology follow-up in their record.

Here you will find the code of every analysis, and every table of the article as a CSV file. [Individual patient data are not included](#why-there-are-no-patient-data).

*Résumé en français [en bas de page](#en-français).*

## Where to find each result

| In the article | Script | Published values |
|---|---|---|
| Figure 1 | [1_participants.R](R/1_participants.R) | [figure_1_counts.csv](published_results/figure_1_counts.csv) |
| Table 1, Supplementary Table 4 | [1_participants.R](R/1_participants.R) | [table_1.csv](published_results/table_1.csv), [supplementary_table_4.csv](published_results/supplementary_table_4.csv) |
| Table 2, Supplementary Table 5 | [2_primary_outcome.R](R/2_primary_outcome.R) | [table_2.csv](published_results/table_2.csv), [supplementary_table_5.csv](published_results/supplementary_table_5.csv) |
| Table 3 | [3_agreement.R](R/3_agreement.R) | [table_3.csv](published_results/table_3.csv) |
| Table 4 | [4_renal_tests.R](R/4_renal_tests.R) | [table_4.csv](published_results/table_4.csv) |
| Supplementary Table 2 | [5_diagnostic_accuracy.R](R/5_diagnostic_accuracy.R) | [counts](published_results/supplementary_table_2_counts.csv), [accuracy](published_results/supplementary_table_2_accuracy.csv) |
| Supplementary Table 3 | [6_feasibility_acceptability.R](R/6_feasibility_acceptability.R) | [feasibility](published_results/supplementary_table_3_feasibility.csv), [patients](published_results/supplementary_table_3_patients.csv), [GPs](published_results/supplementary_table_3_gps.csv) |

Each script also has a `text_` file in [published_results/](published_results/), with the numbers quoted in the text of the article and in the notes of the tables. The points given to each answer (Box 1) are in the function `predictr_points()` of [functions.R](R/functions.R).

The original scripts of the medical thesis on which the article is based are kept, in French, in [thesis_fr/](thesis_fr/). The scripts in `R/` replace them and give the results of the article.

To understand the variables, start with the [definitions](docs/definitions.md), then the [data dictionary](docs/data_dictionary.csv).

## Checking the results

1. Click on the green button "Code", then "Download ZIP", and unzip the folder.
2. Open `predict-r-analyse.Rproj` in RStudio.
3. Install the three packages needed: `install.packages(c("dplyr", "here", "readxl"))`

**From the published counts.** `source("R/check_from_counts.R")` recalculates the percentages, confidence intervals, P values and kappas from the counts given in the tables. All 130 results checked in this way agree with the article. The counts themselves, the medians and their tests, the trend test, and the analyses of items needed, dipstick points and anti-inflammatory drugs need the individual data.

**On fictitious patients.** `source("run_all.R")` runs the whole analysis on 139 invented patients ([example_data/](example_data/)). The results have no medical meaning, but they show that the code works and what each step does.

**On the study data.** When the study files are in [data/](data/), the same command runs the real analysis and compares every value with the article.

## Why there are no patient data

The information leaflet given to the patients did not mention data sharing, so their individual data cannot be published, even without names. For any question about the data, please use the contact below.

## Corrections and unplanned analyses

Checks led to a few corrections of the data, and some analyses were not in the protocol. Both are listed in the [definitions](docs/definitions.md#corrections).

## Software

The results of the article were obtained with R 4.5.2. The investigator ran all the analyses. An AI assistant (Claude, Anthropic) reviewed this code, rewrote it in English, wrote some post hoc analyses and recomputed the results as a check, as stated in the article.

## Licence and contact

[CC BY 4.0](LICENSE). Alexis Texier, Department of General Practice, Faculty of Health, University of Toulouse, France: texier.med@gmail.com

## En français

Ce dépôt accompagne l'article sur Predict-R, un autoquestionnaire numérique qui estime le risque de maladie rénale chronique. Il contient le code R de toutes les analyses et tous les tableaux de l'article, mais aucune donnée individuelle : la notice remise aux patients ne prévoyait pas de partage des données. `run_all.R` lance l'analyse complète sur des patients fictifs. Les scripts d'origine de la thèse de médecine générale (Université de Toulouse, 2026) sont dans [thesis_fr/](thesis_fr/).
