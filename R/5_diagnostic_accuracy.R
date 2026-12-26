# Exploratory diagnostic accuracy for CKD: Supplementary Table 2.

source(here::here("R", "functions.R"))

# Patients with at least one eGFR or uACR result. The thresholds define CKD only
# if they persist for more than 3 months: this was checked in the records, and
# every case is a patient with known CKD (see the last table).
tested <- analysable(read_patients()) |>
  filter(!is.na(rec_egfr) | !is.na(rec_uacr)) |>
  mutate(
    ckd_by_results = (!is.na(rec_egfr) & rec_egfr < 60) | (!is.na(rec_uacr) & rec_uacr >= 3),
    ckd = ckd_by_results | yes(ckd_with_proteinuria)
  )


# 2 x 2 table ------------------------------------------------------------------

counts <- function(d) {
  with(d, data.frame(
    c("At risk (orange or red)", "Green", "Total"),
    c(sum(at_risk & ckd), sum(!at_risk & ckd), sum(ckd)),
    c(sum(at_risk & !ckd), sum(!at_risk & !ckd), sum(!ckd)),
    c(sum(at_risk), sum(!at_risk), length(ckd))
  ))
}
save_table(counts(tested), "supplementary_table_2_counts",
           c("Predict-R classification", "CKD", "No CKD detected", "Total"))


# Accuracy, with Clopper-Pearson intervals -------------------------------------

accuracy_line <- function(label, x, n) {
  data.frame(label, fraction = sprintf("%d/%d", x, n),
             percent(x, n), ci_text(exact_ci(x, n)))
}
accuracy <- function(d) {
  with(d, rbind(
    accuracy_line("Sensitivity", sum(at_risk & ckd), sum(ckd)),
    accuracy_line("Specificity", sum(!at_risk & !ckd), sum(!ckd)),
    accuracy_line("Positive predictive value", sum(at_risk & ckd), sum(at_risk)),
    accuracy_line("Negative predictive value", sum(!at_risk & !ckd), sum(!at_risk))
  ))
}
save_table(accuracy(tested), "supplementary_table_2_accuracy",
           c("Measure", "n/N", "Estimate, %", "95% CI, %"))


# Numbers given in the text and in the notes of the tables ---------------------

# One patient was counted as having CKD after the results were known
# (docs/definitions.md): results if this patient is counted as not having CKD.
patient_not_counted <- accuracy(mutate(tested, ckd = ckd_by_results))

save_table(tribble(
  ~number, ~value,
  "Patients with a uACR result",
    ratio(sum(yes(tested$rec_uacr_available) & !is.na(tested$rec_uacr)), nrow(tested)),
  "Cases that met the definition of known CKD",
    ratio(sum(tested$ckd & yes(tested$rec_known_ckd)), sum(tested$ckd)),
  "Patient with proteinuria counted as not having CKD: sensitivity",
    patient_not_counted$fraction[1],
  "Patient with proteinuria counted as not having CKD: positive predictive value",
    patient_not_counted$fraction[3]
), "text_5_diagnostic_accuracy", c("Number", "Value"))
