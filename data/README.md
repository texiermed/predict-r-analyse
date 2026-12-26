# Study data (not public)

This folder is empty on GitHub. [Why there are no patient data](../README.md#why-there-are-no-patient-data)

To run the analysis on the study data, place these four files here, then run `run_all.R`:

| File | Content |
|---|---|
| `CRD_PredictRVF_data.xlsx` | Sheet `donnees`: one row per included patient, 67 variables ([data dictionary](../docs/data_dictionary.csv)) |
| `corrections.csv` | Corrections that concern a single patient, one per line: `id`, `variable`, `value`, `reason` |
| `satisfaction_patient.csv` | Satisfaction questionnaires returned by patients |
| `satisfaction_medecin.csv` | Satisfaction questionnaires returned by GPs |

The files of [example_data/](../example_data/) have the same structure. Git ignores everything placed in this folder.
