# Shared functions, loaded at the top of every analysis script.
#
#   1. Reading the data: read_patients(), analysable()
#   2. Preparing them:   apply_corrections(), derive_variables()
#   3. Statistics:       wilson_ci(), exact_ci(), cohen_kappa()
#   4. Presentation:     n_pct(), median_iqr(), ci_text(), p_text(), ...

suppressPackageStartupMessages({
  library(dplyr)
  library(here)
})
options(width = 200)


# 1. Reading the data ----------------------------------------------------------

# The study data are not public. Without them, the scripts run on the fictitious
# patients of example_data/, so that anyone can see the code work.
study_file <- here("data", "CRD_PredictRVF_data.xlsx")
has_study_data <- file.exists(study_file)

data_path <- function(file) {
  here(if (has_study_data) "data" else "example_data", file)
}

read_csv_utf8 <- function(file) {
  read.csv(file, fileEncoding = "UTF-8", na.strings = c("", "NA"),
           check.names = FALSE, stringsAsFactors = FALSE)
}

# One row per included patient, with corrected data, the variable names of
# docs/data_dictionary.csv and the derived variables of docs/definitions.md.
read_patients <- function() {
  if (has_study_data) {
    patients <- readxl::read_excel(study_file, sheet = "donnees",
                                   na = c("", "NA"))
  } else {
    message("Study data not found: running on FICTITIOUS example patients. ",
            "The results will differ from the article.")
    patients <- read_csv_utf8(data_path("patients.csv"))
  }

  patients |>
    as.data.frame() |>
    rename_and_type() |>
    apply_corrections(read_csv_utf8(data_path("corrections.csv"))) |>
    derive_variables()
}

# Patients whose medical record was accessible: population of every comparison
# between Predict-R and the record.
analysable <- function(patients) filter(patients, !is.na(identified))

# Replaces the French names of the data file with those of the data dictionary,
# and gives each variable its type.
rename_and_type <- function(d) {
  dictionary <- read_csv_utf8(here("docs", "data_dictionary.csv"))
  dictionary <- filter(dictionary, variable != "investigator_notes")

  missing <- setdiff(dictionary$name_in_data_file, names(d))
  if (length(missing) > 0) {
    stop("Variables missing from the data file: ",
         paste(missing, collapse = ", "))
  }

  d <- d[dictionary$name_in_data_file]
  names(d) <- dictionary$variable
  for (i in seq_len(nrow(dictionary))) {
    d[[i]] <- switch(dictionary$type[i],
                     "0/1"    = ,
                     "number" = as.numeric(d[[i]]),
                     "date"   = as.Date(d[[i]]),
                     as.character(d[[i]]))
  }
  d
}


# 2. Preparing the data --------------------------------------------------------

# Corrections made after checks of the data (docs/definitions.md).
# They are kept in a separate private file, because each line gives a study number:
# id, variable, corrected value, reason. The original data file is not modified.
apply_corrections <- function(d, corrections) {
  d$ckd_with_proteinuria <- 0

  for (i in seq_len(nrow(corrections))) {
    patient  <- d$id == corrections$id[i]
    variable <- corrections$variable[i]
    value    <- corrections$value[i]
    stopifnot(sum(patient) == 1, variable %in% names(d))
    if (is.numeric(d[[variable]])) value <- as.numeric(value)
    d[patient, variable] <- value
  }
  d
}

# 0/1 variables: missing counts as "no" (nothing found in the record).
yes <- function(x) !is.na(x) & x == 1

derive_variables <- function(d) {
  d |>
    mutate(
      # Predict-R
      risk_level = factor(risk_level, levels = c("vert", "orange", "rouge"),
                          labels = c("Green", "Orange", "Red")),
      at_risk = risk_level %in% c("Orange", "Red"),

      # Primary outcome: classified as at risk but not identified in the record
      not_identified = identified == 0,

      # Number of screening criteria recorded, out of the 12 of French guidance
      n_criteria =
        yes(rec_hypertension) + yes(rec_diabetes) + yes(rec_obesity) +
        yes(rec_cardiovascular) + yes(rec_heart_failure) +
        yes(rec_autoimmune) + yes(rec_urological) + yes(rec_family_history) +
        yes(rec_past_acute_kidney) + yes(rec_nephrotoxic_drugs) +
        (yes(rec_iodinated_contrast) | yes(rec_radiotherapy)) +
        yes(rec_occupational_toxics),
      any_criterion = n_criteria >= 1,
      criteria_group = cut(n_criteria, c(-Inf, 0, 2, Inf),
                           labels = c("0", "1 to 2", "3 or more")),

      # Renal tests recorded since 1 January 2025. "Ordered, not done" means that
      # both tests were ordered. An eGFR value counts even if the box "eGFR
      # available" had not been ticked.
      egfr = yes(rec_egfr_available) | yes(rec_ordered_not_done) |
        !is.na(rec_egfr),
      urine_test = yes(rec_uacr_available) | yes(rec_protein_creatinine) |
        yes(rec_urinary_albumin) | yes(rec_urinary_protein) |
        yes(rec_lab_dipstick) | yes(rec_ordered_not_done),
      renal_tests = factor(
        case_when(yes(rec_nephrology) ~ "Nephrology follow-up",
                  egfr & urine_test   ~ "Complete screening",
                  egfr                ~ "eGFR alone",
                  urine_test          ~ "Urine test alone",
                  TRUE                ~ "No renal test"),
        levels = c("No renal test", "eGFR alone", "Urine test alone",
                   "Complete screening", "Nephrology follow-up")),
      complete_screening = renal_tests == "Complete screening"
    )
}

# Points of each Predict-R item (Box 1 of the article), one column per item.
predictr_points <- function(d) {
  with(d, data.frame(
    preterm_birth       = 1 * yes(pr_preterm_birth),
    diabetes            = case_when(
      yes(pr_diabetes) & pr_diabetes_duration == ">=5_ans" ~ 4,
      yes(pr_diabetes) & pr_diabetes_duration == "<5_ans"  ~ 2,
      TRUE                                                 ~ 0),
    hypertension        = 2 * yes(pr_hypertension),
    smoking             = 1 * yes(pr_smoking),
    dyslipidaemia       = 1 * yes(pr_dyslipidaemia),
    cardiovascular      = 1 * yes(pr_cardiovascular),
    heart_failure       = 1 * yes(pr_heart_failure),
    obesity             = 1 * (!is.na(pr_bmi) & pr_bmi > 30),
    urological          = 3 * yes(pr_urological),
    nsaid               = 1 * yes(pr_nsaid),
    iodinated_contrast  = 1 * yes(pr_iodinated_contrast),
    radiotherapy        = 1 * yes(pr_radiotherapy),
    dipstick_haematuria = 6 * yes(pr_dipstick_haematuria),
    dipstick_protein    = 6 * yes(pr_dipstick_proteinuria)
  ))
}

# Risk level given by a score: green <4, orange 4 to 5, red 6 or more.
level_from_score <- function(score) {
  cut(score, c(-Inf, 4, 6, Inf), right = FALSE,
      labels = c("Green", "Orange", "Red"))
}


# 3. Statistics ----------------------------------------------------------------

# Wilson score interval of a proportion (Wilson, 1927).
wilson_ci <- function(x, n) {
  z <- qnorm(0.975)
  p <- x / n
  centre <- p + z^2 / (2 * n)
  margin <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  c(lower = centre - margin, upper = centre + margin) / (1 + z^2 / n)
}

# Clopper-Pearson (exact) interval of a proportion.
exact_ci <- function(x, n) {
  setNames(as.numeric(binom.test(x, n)$conf.int), c("lower", "upper"))
}

# Cohen's kappa for a 2 x 2 table, with its large-sample 95% CI
# (Fleiss, Cohen and Everitt, 1969), observed agreement and PABAK.
cohen_kappa <- function(tab) {
  n <- sum(tab)
  p <- tab / n
  row <- rowSums(p)
  col <- colSums(p)
  observed <- sum(diag(p))
  expected <- sum(row * col)
  kappa <- (observed - expected) / (1 - expected)

  disagreement <- p * outer(col, row, "+")^2
  diag(disagreement) <- 0
  term_1 <- sum(diag(p) * (1 - (row + col) * (1 - kappa))^2)
  term_2 <- (1 - kappa)^2 * sum(disagreement)
  term_3 <- (kappa - expected * (1 - kappa))^2
  se <- sqrt((term_1 + term_2 - term_3) / n) / (1 - expected)

  list(kappa = kappa,
       ci = c(lower = kappa - qnorm(0.975) * se,
              upper = kappa + qnorm(0.975) * se),
       agreement = observed,
       pabak = 2 * observed - 1)
}

# 2 x 2 table of two yes/no variables, "yes" first.
two_by_two <- function(a, b) {
  table(factor(a, c(TRUE, FALSE)), factor(b, c(TRUE, FALSE)))
}


# 4. Presentation --------------------------------------------------------------

# Rounds halves up (31.25 gives 31.3), as in the article.
round_half_up <- function(x, digits = 0) {
  floor(x * 10^digits + 0.5 + 1e-8) / 10^digits
}

number <- function(x, digits = 1) {
  formatC(round_half_up(x, digits), format = "f", digits = digits)
}

percent <- function(x, n) number(100 * x / n)

# "34 (65.4)"
n_pct <- function(x, n) sprintf("%d (%s)", as.integer(x), percent(x, n))

# "34/52 (65.4%)"
ratio <- function(x, n) sprintf("%d/%d (%s%%)", as.integer(x), as.integer(n),
                                percent(x, n))

# "51.8 to 76.8", from an interval of proportions
ci_text <- function(ci) paste(number(100 * ci), collapse = " to ")

# "53 (38 to 63)". Quartiles: definition 2 of quantile(), which is the default
# of the gtsummary package used for the first version of the tables.
median_iqr <- function(x, digits = 0, type = 2) {
  q <- number(quantile(x, c(0.5, 0.25, 0.75), na.rm = TRUE, type = type), digits)
  sprintf("%s (%s to %s)", q[1], q[2], q[3])
}

p_text <- function(p) {
  case_when(p < 0.001 ~ "<0.001",
            p > 0.99  ~ ">0.99",
            p < 0.1   ~ number(p, 3),
            TRUE      ~ number(p, 2))
}

# Prints a table and writes it to output/, as a CSV file named after the table
# of the article. Files made from the example patients start with "example_".
save_table <- function(table, name, headers = names(table)) {
  table <- setNames(as.data.frame(table), headers)
  dir.create(here("output"), showWarnings = FALSE)
  file <- paste0(if (!has_study_data) "example_", name, ".csv")
  write.csv(table, here("output", file), row.names = FALSE, na = "",
            fileEncoding = "UTF-8")
  cat("\n", file, "\n", sep = "")
  print(table, row.names = FALSE, right = FALSE)
}
