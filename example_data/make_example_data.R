# Creates the FICTITIOUS patients used to run the code without the study data.
#
# Every value is drawn at random with round probabilities chosen for the
# purpose. Nothing comes from the study data, and nothing was fitted to them.
# Only the size of the file (139 patients, 9 without an accessible record) and
# its structure are the same, so that every line of the code is used.

source(here::here("R", "functions.R"))
set.seed(1)

n <- 139
yes_with <- function(p) rbinom(n, 1, p)
some_dates <- function(from, to) {
  as.Date(from) + sample(0:as.integer(as.Date(to) - as.Date(from)), n, TRUE)
}
# The patient's answer agrees with the record nine times out of ten.
reported <- function(x) ifelse(runif(n) < 0.9, x, 1 - x)


# Medical record ---------------------------------------------------------------

d <- data.frame(id = sprintf("EXAMPLE%03d", 1:n))
d$inclusion_date <- some_dates("2026-05-18", "2026-05-30")
d$rec_age <- sample(18:90, n, TRUE)
d$rec_sex <- sample(c("F", "M"), n, TRUE)

d$rec_antihypertensive <- yes_with(0.25)
d$rec_antidiabetic     <- yes_with(0.15)
d$rec_hypertension     <- pmax(d$rec_antihypertensive, yes_with(0.05))
d$rec_diabetes         <- pmax(d$rec_antidiabetic, yes_with(0.05))
for (v in c("obesity", "cardiovascular", "urological", "smoking", "dyslipidaemia")) {
  d[[paste0("rec_", v)]] <- yes_with(0.2)
}
for (v in c("heart_failure", "autoimmune", "family_history", "past_acute_kidney",
            "nephrotoxic_drugs", "iodinated_contrast", "radiotherapy",
            "occupational_toxics", "rare_kidney_disease", "preterm_birth",
            "nsaid", "nephroprotective")) {
  d[[paste0("rec_", v)]] <- yes_with(0.05)
}

# Renal tests: usual results, then two tests ordered but not performed (first
# two patients) and four eGFR values without the box "available" ticked.
d$rec_egfr_available <- yes_with(0.6)
d$rec_ordered_not_done <- 0
d$rec_egfr <- ifelse(d$rec_egfr_available == 1, round(rnorm(n, 85, 20)), NA)
d$rec_egfr_date <- as.Date(ifelse(d$rec_egfr_available == 1,
                                  some_dates("2025-01-01", "2026-05-17"), NA))
d$rec_uacr_available <- d$rec_egfr_available * yes_with(0.3)
d$rec_uacr <- ifelse(d$rec_uacr_available == 1, round(rexp(n, 0.4), 1), NA)
for (v in c("protein_creatinine", "urinary_albumin", "lab_dipstick", "urinary_protein")) {
  d[[paste0("rec_", v)]] <- d$rec_egfr_available * yes_with(0.05)
}
d[1:2, c("rec_egfr_available", "rec_egfr", "rec_egfr_date", "rec_uacr")] <- NA
d$rec_egfr_available[1:2] <- 0
d$rec_ordered_not_done[1:2] <- 1
d$rec_uacr_available[1:2] <- 1
unticked <- head(which(d$rec_egfr_available == 1), 4)
d$rec_egfr_available[unticked] <- 0

d$rec_nephrology <- yes_with(0.05)
d$rec_nephrology_date <- as.Date(ifelse(d$rec_nephrology == 1,
                                        some_dates("2025-01-01", "2026-05-17"), NA))
low_egfr <- !is.na(d$rec_egfr) & d$rec_egfr < 60
high_uacr <- !is.na(d$rec_uacr) & d$rec_uacr >= 3
d$rec_known_ckd <- 1 * (low_egfr | high_uacr | d$rec_nephrology == 1)
d$rec_ckd_criterion <- case_when(d$rec_nephrology == 1 ~ "nephro_MRC",
                                 low_egfr              ~ "DFG_confirme",
                                 high_uacr             ~ "alb_persistante")
d$rec_ckd_stage <- ifelse(d$rec_known_ckd == 1, "inconnu", NA)

d$identified <- 1 * (
  d$rec_nephrology == 1 |
    ((!is.na(d$rec_egfr) | d$rec_ordered_not_done == 1) &
       (d$rec_uacr_available + d$rec_protein_creatinine + d$rec_urinary_albumin +
          d$rec_lab_dipstick + d$rec_urinary_protein) > 0))


# Predict-R questionnaire ------------------------------------------------------

d$pr_age <- d$rec_age
for (v in c("preterm_birth", "diabetes", "hypertension", "smoking", "dyslipidaemia",
            "cardiovascular", "heart_failure", "urological", "nsaid",
            "iodinated_contrast", "radiotherapy")) {
  d[[paste0("pr_", v)]] <- reported(d[[paste0("rec_", v)]])
}
d$pr_diabetes_duration <- ifelse(d$pr_diabetes == 1,
                                 sample(c("<5_ans", ">=5_ans"), n, TRUE), NA)
d$pr_height_cm <- sample(150:195, n, TRUE)
d$pr_bmi <- round(ifelse(reported(d$rec_obesity) == 1, runif(n, 30.1, 40), runif(n, 18, 30)), 1)
d$pr_weight_kg <- round(d$pr_bmi * (d$pr_height_cm / 100)^2)
d$pr_dipstick_done <- yes_with(0.2)
d$pr_dipstick_haematuria <- ifelse(d$pr_dipstick_done == 1, yes_with(0.2), NA)
d$pr_dipstick_proteinuria <- ifelse(d$pr_dipstick_done == 1, yes_with(0.2), NA)
d$pr_registered_gp <- 1
d$pr_agrees_to_share <- yes_with(0.5)
d$pr_score <- rowSums(predictr_points(d))
d$risk_level <- c(Green = "vert", Orange = "orange", Red = "rouge")[
  as.character(level_from_score(d$pr_score))]

d$completion_mode <- sample(c("AUTO_SMART", "AIDE_SMART", "AIDE_PC", NA), n, TRUE,
                            prob = c(0.5, 0.2, 0.2, 0.1))
d$withdrew <- 0
d$investigator_notes <- NA


# Data-entry errors, put right by corrections.csv ------------------------------

d$rec_uacr_available[1] <- 0
albuminuria <- head(which(high_uacr & !low_egfr & d$rec_nephrology == 0), 2)
corrections <- rbind(
  data.frame(id = d$id[1], variable = "rec_uacr_available", value = "1",
             reason = "uACR ordered but not performed, coded 0 by mistake"),
  data.frame(id = d$id[albuminuria], variable = "rec_known_ckd", value = "1",
             reason = "Persistent albuminuria found when the record was checked"),
  data.frame(id = d$id[albuminuria], variable = "rec_ckd_criterion", value = "alb_persistante",
             reason = "Persistent albuminuria found when the record was checked"))
d$rec_known_ckd[albuminuria] <- 0
d$rec_ckd_criterion[albuminuria] <- NA

with_proteinuria <- which(d$rec_nephrology == 1 & !is.na(d$rec_egfr) &
                            !low_egfr & is.na(d$rec_uacr))[1]
if (!is.na(with_proteinuria)) {
  corrections <- rbind(corrections, data.frame(
    id = d$id[with_proteinuria], variable = "ckd_with_proteinuria", value = "1",
    reason = "Nephrology follow-up for CKD with proteinuria, without uACR"))
}


# Nine patients without an accessible record -----------------------------------

no_record <- sample(setdiff(1:n, match(corrections$id, d$id)), 9)
d[no_record, c(grep("^rec_", names(d), value = TRUE), "identified")] <- NA


# Satisfaction questionnaires (same column order as the online forms) ----------

agree <- c("Tout à fait d'accord", "Plutôt d'accord", "Plutôt pas d'accord",
           "Pas du tout d'accord")
answers <- function(n, p) sample(agree, n, TRUE, p)
satisfaction_patients <- data.frame(
  time = NA, easy = answers(40, c(6, 3, 1, 0)), length = answers(40, c(6, 3, 1, 0)),
  understood = answers(40, c(6, 3, 1, 0)), intrusive = sample(c("Oui", "Non"), 40, TRUE, c(1, 9)),
  which_ones = NA, understand_risk = c(rep(NA, 5), answers(35, c(4, 4, 1, 1))),
  discuss_with_gp = sample(c("Oui", "Peut-être", "Non"), 40, TRUE),
  recommend = answers(40, c(6, 4, 0, 0)), score = sample(5:10, 40, TRUE), comments = NA)
satisfaction_gps <- data.frame(time = rep(NA, 9))
for (item in paste0("item_", 1:7)) satisfaction_gps[[item]] <- answers(9, c(5, 3, 1, 0))
satisfaction_gps$barriers <- NA
satisfaction_gps$suggestions <- NA


# Files, with the variable names of the study file -----------------------------

dictionary <- read_csv_utf8(here("docs", "data_dictionary.csv"))
d <- d[dictionary$variable]
names(d) <- dictionary$name_in_data_file
write_example <- function(x, file) {
  write.csv(x, here("example_data", file), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
write_example(d, "patients.csv")
write_example(corrections, "corrections.csv")
write_example(satisfaction_patients, "satisfaction_patients.csv")
write_example(satisfaction_gps, "satisfaction_gps.csv")
