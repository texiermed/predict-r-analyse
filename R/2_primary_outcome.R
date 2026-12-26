# Primary outcome: Table 2, Supplementary Table 5 and post hoc analyses.
#
# Primary outcome: among patients classified as at risk (orange or red), the
# proportion not identified in the medical record, compared with 10%.

source(here::here("R", "functions.R"))

analysed  <- analysable(read_patients())
at_risk   <- filter(analysed, at_risk)
known_ckd <- yes(at_risk$rec_known_ckd)


# Check ------------------------------------------------------------------------

# "Identified" was entered during the record review. It should match its
# definition: eGFR and urine test (ordered or performed), or nephrology follow-up.
by_definition <- with(analysed, (egfr & urine_test) | yes(rec_nephrology))
matches <- by_definition == !analysed$not_identified
cat("\nCheck: \"identified\" matches its definition for",
    ratio(sum(matches), nrow(analysed)), "patients.\n")
if (!all(matches)) {
  warning(sum(!matches), " patient(s): \"identified\" does not match its definition")
}


# Table 2 ----------------------------------------------------------------------

# Two-sided exact binomial test against a reference proportion.
p_versus <- function(x, n, reference) binom.test(x, n, reference)$p.value

outcome_line <- function(label, not_identified, tested) {
  n <- length(not_identified)
  x <- sum(not_identified)
  data.frame(
    group = label,
    n = n,
    identified = n_pct(n - x, n),
    not_identified = n_pct(x, n),
    ci = if (tested) ci_text(wilson_ci(x, n)) else "N/A",
    p = if (tested) p_text(p_versus(x, n, 0.10)) else "N/A"
  )
}

outcome <- split(analysed$not_identified, analysed$risk_level)
save_table(rbind(
  outcome_line("Green", outcome$Green, tested = FALSE),
  outcome_line("Orange", outcome$Orange, tested = FALSE),
  outcome_line("Red", outcome$Red, tested = FALSE),
  outcome_line("At risk (orange or red), primary outcome",
               at_risk$not_identified, tested = TRUE),
  outcome_line("At risk, excluding known CKD",
               at_risk$not_identified[!known_ckd], tested = TRUE),
  outcome_line("Total", analysed$not_identified, tested = FALSE)
), "table_2", c("Predict-R risk level", "n", "Identified, n (%)", "Not identified, n (%)",
             "95% CI, %", "P value versus 10%"))


# Supplementary Table 5: subgroups of patients at risk -------------------------

age_group <- factor(case_when(at_risk$rec_age < 40  ~ "Age <40 years",
                              at_risk$rec_age <= 60 ~ "Age 40 to 60 years",
                              TRUE                  ~ "Age >60 years"),
                    levels = c("Age <40 years", "Age 40 to 60 years", "Age >60 years"))
criteria <- factor(at_risk$criteria_group,
                   labels = c("No screening criterion", "1 to 2 screening criteria",
                              "3 or more screening criteria"))
sex <- factor(at_risk$rec_sex, levels = c("F", "M"),
              labels = c("Women (post hoc)", "Men (post hoc)"))
everyone <- factor(rep("All patients classified as at risk", nrow(at_risk)))

subgroup_lines <- function(group) {
  p <- if (nlevels(group) > 1) {
    p_text(fisher.test(table(group, at_risk$not_identified))$p.value)
  } else {
    "N/A"
  }
  bind_rows(lapply(levels(group), function(level) {
    x <- sum(at_risk$not_identified[group == level])
    n <- sum(group == level)
    data.frame(level, n, n_pct(x, n), ci_text(wilson_ci(x, n)), p)
  }))
}
save_table(bind_rows(lapply(list(age_group, criteria, sex, everyone), subgroup_lines)),
           "supplementary_table_5",
           c("Subgroup", "n", "Not identified, n (%)", "95% CI, %", "P value between groups"))


# Post hoc: which items led to the at-risk classification? ---------------------

# An item is "needed" when the score without its points falls below 4, so that
# the patient would have been classified as green.
not_identified <- filter(at_risk, not_identified)
points <- predictr_points(not_identified)
stopifnot(rowSums(points) == not_identified$pr_score)

needed <- function(item_points) {
  item_points > 0 & not_identified$pr_score - item_points < 4
}
urological <- needed(points$urological)
smoking_or_dyslipidaemia <- needed(points$smoking + points$dyslipidaemia)

# Are the factors reported by the patient also in the record?
smoking_or_dyslipidaemia_recorded <- with(not_identified,
  (!yes(pr_smoking) | yes(rec_smoking)) &
    (!yes(pr_dyslipidaemia) | yes(rec_dyslipidaemia)))


# Numbers given in the text and in the notes of the tables ---------------------

n_not_identified <- nrow(not_identified)

p_threshold <- function(reference) {
  p_text(p_versus(n_not_identified, nrow(at_risk), reference))
}

save_table(tribble(
  ~number, ~value,
  "Primary outcome versus 20% / 30% / 40% / 50% (exploratory)",
    paste(sapply(c(0.2, 0.3, 0.4, 0.5), p_threshold), collapse = " / "),
  "Identified, by risk level (Fisher's exact test)",
    p_text(fisher.test(table(analysed$not_identified, analysed$risk_level))$p.value),
  "Not identified, with at least one screening criterion",
    ratio(sum(not_identified$any_criterion), n_not_identified),
  "Not identified, score of exactly 4",
    ratio(sum(not_identified$pr_score == 4), n_not_identified),
  "Urological item needed", ratio(sum(urological), n_not_identified),
  "Of these, urological disease recorded",
    ratio(sum(urological & yes(not_identified$rec_urological)), sum(urological)),
  "Smoking or dyslipidaemia needed",
    ratio(sum(smoking_or_dyslipidaemia), n_not_identified),
  "Of these, smoking or dyslipidaemia recorded",
    ratio(sum(smoking_or_dyslipidaemia & smoking_or_dyslipidaemia_recorded),
          sum(smoking_or_dyslipidaemia)),
  "At least one of these items needed",
    ratio(sum(urological | smoking_or_dyslipidaemia), n_not_identified)
), "text_2_primary_outcome", c("Number", "Value"))
