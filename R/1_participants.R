# Participants: counts of Figure 1, Table 1 and Supplementary Table 4.

source(here::here("R", "functions.R"))

patients <- read_patients()
analysed <- analysable(patients)


# Figure 1: study flow chart ---------------------------------------------------

# Counts exported from the appointment software and the online platform. They
# are not in the patient file, so they are entered here once.
appointments      <- 908
did_not_attend    <- 175
endocrinology     <- 123
aged_under_18     <- 81
teleconsultations <- 13
registrations     <- 155
never_activated   <- 11
not_completed     <- 4
minor_registered  <- 1

eligible  <- appointments - did_not_attend - endocrinology - aged_under_18 -
  teleconsultations
activated <- registrations - never_activated
included  <- nrow(patients)
stopifnot(activated - not_completed - minor_registered == included)

flow <- tribble(
  ~step,                                            ~n,
  "Appointments, 18 to 22 May 2026",                appointments,
  "Excluded: did not attend",                       did_not_attend,
  "Excluded: endocrinology consultations",          endocrinology,
  "Excluded: patients aged <18 years",              aged_under_18,
  "Excluded: teleconsultations",                    teleconsultations,
  "Eligible adult GP appointments",                 eligible,
  "Online registrations initiated",                 registrations,
  "Excluded: accounts never activated",             never_activated,
  "Activated accounts",                             activated,
  "Excluded: questionnaire not completed",          not_completed,
  "Excluded: account holder aged <18 years",        minor_registered,
  "Patients included",                              included,
  "Not analysable: no accessible medical record",   sum(is.na(patients$identified)),
  "Analysable patients",                            nrow(analysed),
  "Green, low risk",                                sum(analysed$risk_level == "Green"),
  "Orange, moderate risk",                          sum(analysed$risk_level == "Orange"),
  "Red, high risk",                                 sum(analysed$risk_level == "Red"),
  "Classified as at risk (orange or red)",          sum(analysed$at_risk),
  "At risk, not identified in the record",          sum(analysed$at_risk & analysed$not_identified),
  "At risk, identified in the record",              sum(analysed$at_risk & !analysed$not_identified)
)
save_table(flow, "figure_1_counts", c("Step", "n"))


# Table 1 and Supplementary Table 4 --------------------------------------------

groups <- list(Total  = rep(TRUE, nrow(analysed)),
               Green  = analysed$risk_level == "Green",
               Orange = analysed$risk_level == "Orange",
               Red    = analysed$risk_level == "Red")

# One line of the table. A yes/no characteristic is given as n (%), with
# Fisher's exact test; a quantitative one as median (IQR), with the
# Kruskal-Wallis test.
yes_no_line <- function(label, x, p = fisher.test(table(x, analysed$risk_level))$p.value) {
  cells <- lapply(groups, function(g) n_pct(sum(x[g]), sum(g)))
  data.frame(Characteristic = label, cells, P = if (is.na(p)) "N/A" else p_text(p))
}
quantitative_line <- function(label, x, digits = 0) {
  cells <- lapply(groups, function(g) median_iqr(x[g], digits))
  p <- kruskal.test(x, analysed$risk_level)$p.value
  data.frame(Characteristic = label, cells, P = p_text(p))
}

# The three categories of number of criteria share a single test.
p_criteria <- fisher.test(table(analysed$criteria_group, analysed$risk_level))$p.value

characteristics <- with(analysed, bind_rows(
  quantitative_line("Age, years, median (IQR)", rec_age),
  yes_no_line("Female sex", rec_sex == "F"),
  quantitative_line("Self-reported BMI, kg/m², median (IQR)", pr_bmi, digits = 1),
  yes_no_line("Hypertension", yes(rec_hypertension)),
  yes_no_line("Diabetes", yes(rec_diabetes)),
  yes_no_line("Obesity", yes(rec_obesity)),
  yes_no_line("Cardiovascular disease", yes(rec_cardiovascular)),
  yes_no_line("Heart failure", yes(rec_heart_failure)),
  yes_no_line("Autoimmune or systemic disease", yes(rec_autoimmune)),
  yes_no_line("Urological disease", yes(rec_urological)),
  yes_no_line("Smoking", yes(rec_smoking)),
  yes_no_line("Dyslipidaemia", yes(rec_dyslipidaemia)),
  yes_no_line("At least one screening criterion", any_criterion),
  yes_no_line("No screening criterion", criteria_group == "0", p_criteria),
  yes_no_line("1 to 2 screening criteria", criteria_group == "1 to 2", p_criteria),
  yes_no_line("3 or more screening criteria", criteria_group == "3 or more", p_criteria),
  yes_no_line("Known CKD", yes(rec_known_ckd)),
  yes_no_line("Identified in the record", !not_identified),
  quantitative_line("eGFR, mL/min/1.73 m², median (IQR)", rec_egfr),
  yes_no_line("No eGFR result", is.na(rec_egfr), NA),
  yes_no_line("No renal test", renal_tests == "No renal test", NA),
  yes_no_line("eGFR alone", renal_tests == "eGFR alone", NA),
  yes_no_line("Complete screening", renal_tests == "Complete screening", NA),
  yes_no_line("Nephrology follow-up", renal_tests == "Nephrology follow-up", NA)
))

in_table_1 <- c("Age, years, median (IQR)", "Female sex", "Hypertension",
                "Diabetes", "Obesity", "Cardiovascular disease",
                "Urological disease", "Smoking", "Dyslipidaemia",
                "At least one screening criterion", "Known CKD",
                "eGFR, mL/min/1.73 m², median (IQR)")

headers <- c("Characteristic",
             sprintf("%s, n = %d", names(groups), sapply(groups, sum)),
             "P value")
save_table(filter(characteristics, Characteristic %in% in_table_1),
           "table_1", headers)
save_table(filter(characteristics, Characteristic != "At least one screening criterion"),
           "supplementary_table_4", headers)


# Numbers given in the text and in the notes of the tables ---------------------

# Known CKD without a coded diagnosis, a nephrology letter or a low eGFR
albuminuria_only <- filter(analysed, yes(rec_known_ckd),
                           rec_ckd_criterion == "alb_persistante")

save_table(tribble(
  ~number, ~value,
  "Estimated participation", ratio(included, eligible),
  "Activated accounts leading to inclusion", ratio(included, activated),
  "Not analysable, green / orange / red",
    paste(table(patients$risk_level[is.na(patients$identified)]), collapse = " / "),
  "Classified as at risk", ratio(sum(analysed$at_risk), nrow(analysed)),
  "Known CKD classified as at risk",
    ratio(sum(yes(analysed$rec_known_ckd) & analysed$at_risk), sum(yes(analysed$rec_known_ckd))),
  "Known CKD resting only on persistent albuminuria", as.character(nrow(albuminuria_only)),
  "Of these, with diabetes", as.character(sum(yes(albuminuria_only$rec_diabetes))),
  "Of these, classified as red", as.character(sum(albuminuria_only$risk_level == "Red")),
  "Of these, taking an ACE inhibitor, ARB or SGLT2 inhibitor",
    as.character(sum(yes(albuminuria_only$rec_nephroprotective))),
  "eGFR result available", ratio(sum(!is.na(analysed$rec_egfr)), nrow(analysed)),
  "BMI missing", as.character(sum(is.na(analysed$pr_bmi)))
), "text_1_participants", c("Number", "Value"))
