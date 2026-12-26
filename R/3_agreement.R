# Agreement between Predict-R and the medical record: kappas and Table 3.

source(here::here("R", "functions.R"))

analysed <- analysable(read_patients())


# Overall agreement ------------------------------------------------------------

kappa_text <- function(k) sprintf("%s (%s)", number(k$kappa, 3),
                                  paste(number(k$ci, 3), collapse = " to "))

versus_identified <- cohen_kappa(with(analysed, two_by_two(at_risk, !not_identified)))
versus_criterion  <- cohen_kappa(with(analysed, two_by_two(at_risk, any_criterion)))

# Sensitivity analysis: long-term NSAIDs also counted as a screening criterion.
with_nsaid <- with(analysed, any_criterion | yes(rec_nsaid))
versus_criterion_nsaid <- cohen_kappa(two_by_two(analysed$at_risk, with_nsaid))


# Table 3: item by item --------------------------------------------------------

item_line <- function(label, reported, recorded) {
  k <- cohen_kappa(two_by_two(reported, recorded))
  n <- length(reported)
  data.frame(label, sum(reported), sum(recorded),
             n_pct(sum(reported == recorded), n), number(k$kappa, 2))
}

save_table(with(analysed, rbind(
  item_line("Hypertension", yes(pr_hypertension), yes(rec_hypertension)),
  item_line("Diabetes", yes(pr_diabetes), yes(rec_diabetes)),
  item_line("Obesity", !is.na(pr_bmi) & pr_bmi > 30, yes(rec_obesity)),
  item_line("Cardiovascular disease", yes(pr_cardiovascular), yes(rec_cardiovascular)),
  item_line("Heart failure", yes(pr_heart_failure), yes(rec_heart_failure)),
  item_line("Urological disease", yes(pr_urological), yes(rec_urological)),
  item_line("Smoking", yes(pr_smoking), yes(rec_smoking)),
  item_line("Dyslipidaemia", yes(pr_dyslipidaemia), yes(rec_dyslipidaemia)),
  item_line("Preterm birth", yes(pr_preterm_birth), yes(rec_preterm_birth)),
  item_line("Iodinated contrast exposure", yes(pr_iodinated_contrast), yes(rec_iodinated_contrast)),
  item_line("Abdominal radiotherapy", yes(pr_radiotherapy), yes(rec_radiotherapy)),
  item_line("Regular NSAID use", yes(pr_nsaid), yes(rec_nsaid))
)), "table_3", c("Risk factor", "Reported, n", "Recorded, n", "Agreement, n (%)", "Kappa"))


# Numbers given in the text and in the notes of the tables ---------------------

at_risk_without_criterion <- filter(analysed, at_risk & !any_criterion)
n_green <- sum(!analysed$at_risk)

save_table(tribble(
  ~number, ~value,
  "At risk versus identified, kappa (95% CI)", kappa_text(versus_identified),
  "At risk versus identified, observed agreement (%)", number(100 * versus_identified$agreement),
  "At risk versus identified, PABAK", number(versus_identified$pabak, 3),
  "At risk versus at least one criterion, kappa (95% CI)", kappa_text(versus_criterion),
  "At risk without any criterion", as.character(nrow(at_risk_without_criterion)),
  "Of these, having reported urological disease",
    as.character(sum(yes(at_risk_without_criterion$pr_urological))),
  "Green with at least one criterion",
    ratio(sum(!analysed$at_risk & analysed$any_criterion), n_green),
  "With NSAIDs as a criterion: patients with at least one criterion", as.character(sum(with_nsaid)),
  "With NSAIDs as a criterion: kappa", number(versus_criterion_nsaid$kappa, 3)
), "text_3_agreement", c("Number", "Value"))
