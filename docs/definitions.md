# Definitions

Names written `like_this` are variables. Those of the data file are described in the [data dictionary](data_dictionary.csv): `pr_` for answers to Predict-R, `rec_` for the medical record. The others are calculated by the code: most of them by `derive_variables()` in [functions.R](../R/functions.R), `ckd` in script 5 and `needed()` in script 2.

## Patients

139 patients were included. Nine had no accessible medical record. The other 130 are the analysable patients, used for every comparison with the record.

## Terms used in the article

| Term | Variable | Definition |
|---|---|---|
| At risk | `at_risk` | Classified by Predict-R as orange (score of 4 or 5) or red (6 or more) |
| Identified in the record | `identified` | Complete screening, or nephrology follow-up, recorded between 1 January 2025 and inclusion. Entered during the record review; the code checks that it matches this definition |
| Primary outcome | `not_identified` | Among patients at risk, proportion not identified in the record |
| Complete screening | `complete_screening` | An eGFR and a urine test, ordered or performed, in a patient without nephrology follow-up |
| eGFR | `egfr` | Estimated glomerular filtration rate (CKD-EPI equation), ordered or performed |
| Urine test | `urine_test` | Albumin-to-creatinine ratio (uACR), protein-to-creatinine ratio, urinary albumin or protein, or automated laboratory dipstick |
| Renal tests | `renal_tests` | Exclusive categories, given in this order: nephrology follow-up, complete screening, eGFR alone, urine test alone, no renal test |
| Screening criterion | `n_criteria`, `any_criterion` | The 12 risk factors for which French guidance recommends screening. They are numbered in the data dictionary; iodinated contrast and radiotherapy count as one |
| Known CKD | `rec_known_ckd` | Coded diagnosis, nephrology letter mentioning CKD, or eGFR <60 mL/min/1.73 m², albuminuria or proteinuria on at least two tests more than 3 months apart |
| CKD (Supplementary Table 2) | `ckd` | eGFR <60 mL/min/1.73 m² or uACR of 3 mg/mmol or more, confirmed more than 3 months apart in the record |
| Item needed | `needed()` | Without the points of this item, the patient would have scored less than 4 and been classified as green |

## Corrections

Checks led to a few corrections. The original data file was left unchanged: the code applies them. Those that concern a single patient are read from a private file, because each line gives a study number.

| Patients | What was corrected | Results concerned |
|---|---|---|
| 1 | A uACR ordered but not performed had been entered as absent | Type of urine test (Table 4) |
| 3 | Persistent albuminuria was found when the record was checked: known CKD was added on 10 October 2026, after the first results | Known CKD: 8 patients instead of 5 (Table 1). Primary outcome without known CKD: 34/45 (75.6%) instead of 34/48 (70.8%) (Table 2) |
| 4 | An eGFR value had been entered without ticking "eGFR available": the value is enough | Renal tests (Table 4) |

None of these corrections changes the primary outcome (34/52).

One more decision was made after the results were known. A patient under nephrology follow-up for CKD with proteinuria had no uACR result. This patient was counted as having CKD in Supplementary Table 2; the note of that table also gives the results when the patient is counted as not having CKD.

Nephrotoxic drugs are one of the 12 screening criteria, but were not coded for any patient. Long-term use of anti-inflammatory drugs was recorded as a treatment (`rec_nsaid`). Scripts 3 and 4 give the results obtained when it counts as a criterion.

## Planned and unplanned analyses

**Planned in the protocol approved by the ethics committee:** primary outcome and its 10% threshold, the same without known CKD, subgroups by age and by number of screening criteria, agreement between Predict-R and the record, renal tests, diagnostic accuracy, feasibility and acceptability.

**Not planned:** primary outcome compared with 20% to 50%, PABAK, agreement with the screening criteria, agreement item by item, trend in complete screening by number of criteria, age by completion mode, comparison of women and men, items needed for the at-risk classification, level without the dipstick points, share of uACR among urine tests, anti-inflammatory drugs counted as a criterion.

Only the primary outcome tests a prespecified hypothesis. All the other results are exploratory, without correction for multiple testing.

## Calculation details

- Percentages and other rounded numbers: halves are rounded up (31.25 gives 31.3).
- Quartiles: definition 2 of the R function `quantile()` in Table 1 and Supplementary Table 4, definition 7 in Supplementary Table 3.
- Confidence intervals: Wilson for proportions, Clopper-Pearson for diagnostic accuracy, Fleiss, Cohen and Everitt (1969) for kappa.
- A risk factor not found in the record counts as absent. No missing value was replaced.
- One patient has no weight and height, and so no BMI. This patient counts as not obese in Table 3. The score given by the platform is one point higher than the score recalculated from the answers; the risk level is the same.
