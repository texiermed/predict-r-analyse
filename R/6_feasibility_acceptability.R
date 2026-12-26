# Feasibility and acceptability: Supplementary Table 3.

source(here::here("R", "functions.R"))

patients <- read_patients()
n <- nrow(patients)

satisfaction_patients <- read_csv_utf8(data_path(
  if (has_study_data) "satisfaction_patient.csv" else "satisfaction_patients.csv"))
satisfaction_gps <- read_csv_utf8(data_path(
  if (has_study_data) "satisfaction_medecin.csv" else "satisfaction_gps.csv"))


# Feasibility ------------------------------------------------------------------

# Counts from the appointment software and the online platform (see Figure 1)
appointments    <- 908
eligible        <- 516
registrations   <- 155
never_activated <- 11
activated       <- registrations - never_activated
gps_invited     <- 9

mode <- coalesce(patients$completion_mode, "not recorded")

save_table(tribble(
  ~Feasibility, ~Value,
  "Appointments at the study site, 18 to 22 May 2026", as.character(appointments),
  "Eligible appointments (adults seen in person by a GP)", as.character(eligible),
  "Registrations started on the platform", as.character(registrations),
  "Accounts never activated", ratio(never_activated, registrations),
  "Accounts activated", ratio(activated, registrations),
  "Activated accounts excluded (4 not completed, 1 aged <18 years)", as.character(activated - n),
  "Patients included", as.character(n),
  "Estimated participation (patients included/eligible appointments)", ratio(n, eligible),
  "Completion (patients included/activated accounts)", ratio(n, activated),
  "Completed unaided, on own smartphone", ratio(sum(mode == "AUTO_SMART"), n),
  "Completed with help, on own smartphone", ratio(sum(mode == "AIDE_SMART"), n),
  "Completed with help, on the computer provided", ratio(sum(mode == "AIDE_PC"), n),
  "Completion mode not recorded", ratio(sum(mode == "not recorded"), n),
  "Urine dipstick done", ratio(sum(yes(patients$pr_dipstick_done)), n),
  "Satisfaction questionnaires returned by patients", ratio(nrow(satisfaction_patients), n),
  "Satisfaction questionnaires returned by GPs", ratio(nrow(satisfaction_gps), gps_invited)
), "supplementary_table_3_feasibility")


# Satisfaction -----------------------------------------------------------------

# Answers are in French: "Tout à fait d'accord" (4) to "Pas du tout d'accord" (1).
likert <- function(answer) {
  answer <- tolower(answer)
  case_when(grepl("pas du tout", answer)               ~ 1,
            grepl("plut.*pas", answer)                 ~ 2,
            grepl("plut.*d.accord|plut.*oui", answer)  ~ 3,
            grepl("tout", answer)                      ~ 4)
}
count_answers <- function(answer) {
  level <- likert(answer)
  c(sapply(4:1, function(i) sum(level == i, na.rm = TRUE)), sum(!is.na(level)))
}

# Position of each question in the exported forms
patient_items <- c("Easy to use" = 2, "Appropriate length" = 3,
                   "Understood the questions" = 4,
                   "Helped me understand my risk of kidney disease" = 7,
                   "Would recommend it to others" = 9)
gp_items <- c("Easy for patients to understand" = 2,
              "Result clearly presented" = 3,
              "Could improve identification of patients at risk of CKD" = 4,
              "Could identify at-risk patients they would otherwise have missed" = 5,
              "In favour of its use in some settings" = 6,
              "Would use it in their usual practice" = 7,
              "Would recommend it to colleagues" = 8)

save_table(bind_rows(lapply(names(patient_items), function(item) {
  x <- count_answers(satisfaction_patients[[patient_items[item]]])
  data.frame(item, n_pct(x[1], x[5]), n_pct(x[2], x[5]), n_pct(x[3], x[5]),
             n_pct(x[4], x[5]), x[5])
})), "supplementary_table_3_patients",
c("Patients' answers, n (%)", "Strongly agree", "Somewhat agree",
  "Somewhat disagree", "Strongly disagree", "n"))

save_table(bind_rows(lapply(names(gp_items), function(item) {
  x <- count_answers(satisfaction_gps[[gp_items[item]]])
  data.frame(item, x[1], x[2], x[3] + x[4], x[5])
})), "supplementary_table_3_gps",
c("GPs' answers, n", "Strongly agree", "Somewhat agree",
  "Somewhat or strongly disagree", "n"))


# Numbers given in the text and in the notes of the tables ---------------------

# Quartiles of this script: default definition of quantile() (type 7)
with_mode <- filter(patients, !is.na(completion_mode))
age_by_mode <- tapply(with_mode$pr_age, with_mode$completion_mode, median_iqr, type = 7)
p_age <- kruskal.test(with_mode$pr_age, factor(with_mode$completion_mode))$p.value

# Post hoc: risk level without the points of the urine dipstick
points <- predictr_points(patients)
dipstick_points <- points$dipstick_haematuria + points$dipstick_protein
level_without_dipstick <- level_from_score(patients$pr_score - dipstick_points)
stopifnot(level_from_score(patients$pr_score) == patients$risk_level)
changed <- level_without_dipstick != patients$risk_level

intrusive <- grepl("oui", tolower(satisfaction_patients[[5]]))
discuss   <- satisfaction_patients[[8]]
score     <- as.numeric(satisfaction_patients[[10]])
n_returned <- nrow(satisfaction_patients)

save_table(tribble(
  ~number, ~value,
  "Age, unaided, median (IQR)", age_by_mode[["AUTO_SMART"]],
  "Age, helped on own smartphone, median (IQR)", age_by_mode[["AIDE_SMART"]],
  "Age, helped on the computer provided, median (IQR)", age_by_mode[["AIDE_PC"]],
  "Age by completion mode (Kruskal-Wallis test)", p_text(p_age),
  "Dipstick positive", as.character(sum(dipstick_points > 0)),
  "Level changed without the dipstick points",
    paste(sum(changed), paste(patients$risk_level[changed], "to",
                              level_without_dipstick[changed], collapse = ", "), sep = ": "),
  "Questionnaires completed after 22 May 2026",
    as.character(sum(patients$inclusion_date > as.Date("2026-05-22"))),
  "Objections after inclusion", as.character(sum(yes(patients$withdrew))),
  "Agreed that the result could be sent to the GP",
    ratio(sum(yes(patients$pr_agrees_to_share)), n),
  "Patients who found the questions intrusive", as.character(sum(intrusive)),
  "Wish to discuss the result with the GP: yes", ratio(sum(discuss == "Oui"), n_returned),
  "Wish to discuss the result with the GP: maybe",
    ratio(sum(grepl("tre", discuss)), n_returned),
  "Wish to discuss the result with the GP: no", ratio(sum(discuss == "Non"), n_returned),
  "Overall score out of 10, median (IQR)", median_iqr(score, type = 7),
  "Overall score of 8 or more", ratio(sum(score >= 8, na.rm = TRUE), sum(!is.na(score)))
), "text_6_feasibility_acceptability", c("Number", "Value"))
