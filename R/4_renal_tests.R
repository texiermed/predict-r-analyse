# Renal tests recorded since 1 January 2025: Table 4.

source(here::here("R", "functions.R"))

analysed <- analysable(read_patients())


# Table 4: by presence of a recorded screening criterion -----------------------

renal_tests_column <- function(d) {
  counts <- table(d$renal_tests)
  n_pct(counts, sum(counts))
}
criterion    <- filter(analysed, any_criterion)
no_criterion <- filter(analysed, !any_criterion)
save_table(data.frame(
  levels(analysed$renal_tests),
  renal_tests_column(analysed),
  renal_tests_column(criterion),
  renal_tests_column(no_criterion)
), "table_4", c("Renal tests ordered or performed",
                sprintf("All patients, n = %d", nrow(analysed)),
                sprintf("At least one screening criterion, n = %d", nrow(criterion)),
                sprintf("No screening criterion, n = %d", nrow(no_criterion))))


# Numbers given in the text and in the notes of the tables ---------------------

criterion_and_egfr <- filter(criterion, egfr)
n_complete <- sum(criterion$complete_screening)
n_no_urine <- sum(!criterion_and_egfr$urine_test)

# Complete screening in which the urine test was a uACR (post hoc)
uacr <- criterion$complete_screening & yes(criterion$rec_uacr_available)

p_criterion <- fisher.test(with(analysed, table(any_criterion, complete_screening)))$p.value
p_trend <- with(analysed, prop.trend.test(tapply(complete_screening, criteria_group, sum),
                                          table(criteria_group)))$p.value

# Sensitivity analysis: long-term NSAIDs also counted as a screening criterion.
with_nsaid <- filter(analysed, any_criterion | yes(rec_nsaid))

save_table(tribble(
  ~number, ~value,
  "With a criterion: complete screening", ratio(n_complete, nrow(criterion)),
  "With a criterion: complete screening, 95% CI", ci_text(wilson_ci(n_complete, nrow(criterion))),
  "Complete screening, with versus without a criterion (Fisher's exact test)", p_text(p_criterion),
  "Complete screening, trend by number of criteria (Cochran-Armitage test)", p_text(p_trend),
  "With a criterion: complete screening with a uACR", ratio(sum(uacr), nrow(criterion)),
  "Of these, uACR ordered but not performed",
    as.character(sum(uacr & yes(criterion$rec_ordered_not_done))),
  "With a criterion and an eGFR: no urine test", ratio(n_no_urine, nrow(criterion_and_egfr)),
  "With a criterion and an eGFR: no urine test, 95% CI",
    ci_text(wilson_ci(n_no_urine, nrow(criterion_and_egfr))),
  "Nephrology follow-up: with an eGFR / with a urine test",
    with(filter(analysed, yes(rec_nephrology)), paste(sum(egfr), "/", sum(urine_test))),
  "Complete screening ordered but not performed, all patients",
    as.character(sum(yes(analysed$rec_ordered_not_done))),
  "With NSAIDs as a criterion: complete screening",
    ratio(sum(with_nsaid$complete_screening), nrow(with_nsaid))
), "text_4_renal_tests", c("Number", "Value"))
