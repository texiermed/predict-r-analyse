# Recomputes the published percentages, confidence intervals, P values and
# kappas from the published counts alone. No patient data are needed.
#
# The counts themselves, the medians and their tests, the trend test and the
# analyses of items needed, dipstick points and anti-inflammatory drugs need the
# individual data.

source(here::here("R", "functions.R"))

published <- function(name) {
  read_csv_utf8(here("published_results", paste0(name, ".csv")))
}
# Value of a line of the "text_" files
published_value <- function(name, number) {
  table <- published(name)
  stopifnot(sum(table$Number == number) == 1)
  table$Value[table$Number == number]
}
# First number of a cell: "34 (65.4)" gives 34
count <- function(cell) as.integer(sub("^(\\d+).*", "\\1", cell))

checks <- data.frame()
check <- function(where, what, published, recomputed) {
  checks <<- rbind(checks, data.frame(
    Table = where, Result = what, Published = as.character(published),
    Recomputed = as.character(recomputed),
    Agree = as.character(published) == as.character(recomputed)))
}


# Tables 1 and S4: percentages and Fisher's exact tests ------------------------

for (name in c("table_1", "supplementary_table_4")) {
  table <- published(name)
  n <- count(sub(".*= ", "", names(table)[2:5]))
  counts <- filter(table, !grepl("median", Characteristic))
  for (i in seq_len(nrow(counts))) {
    x <- count(unlist(counts[i, 2:5]))
    check(name, paste0(counts[i, 1], ", n (%)"), paste(counts[i, 2:5], collapse = " | "),
          paste(n_pct(x, n), collapse = " | "))
    p <- counts[i, "P value"]
    if (p != "N/A" && !grepl("criteri", counts[i, 1])) {
      check(name, paste0(counts[i, 1], ", P value"), p,
            p_text(fisher.test(rbind(x[2:4], n[2:4] - x[2:4]))$p.value))
    }
  }
}
criteria <- filter(table, grepl("criteri", Characteristic))
check(name, "Number of screening criteria, P value", criteria[1, "P value"],
      p_text(fisher.test(sapply(criteria[3:5], count))$p.value))
table_1 <- published("table_1")
any_criterion <- count(unlist(table_1[table_1[[1]] == "At least one screening criterion", 2:5]))
check("table_1", "At least one screening criterion, P value",
      table_1[table_1[[1]] == "At least one screening criterion", "P value"],
      p_text(fisher.test(rbind(any_criterion, c(130, 78, 32, 20) - any_criterion)[, 2:4])$p.value))


# Table 2: Wilson intervals and exact binomial tests ---------------------------

table_2 <- published("table_2")
for (i in seq_len(nrow(table_2))) {
  x <- count(table_2[i, "Not identified, n (%)"])
  n <- table_2$n[i]
  check("table_2", table_2[i, 1],
        paste(table_2[i, 3:4], collapse = " | "),
        paste(n_pct(n - x, n), n_pct(x, n), sep = " | "))
  if (table_2[i, "95% CI, %"] != "N/A") {
    check("table_2", paste0(table_2[i, 1], ", 95% CI"), table_2[i, "95% CI, %"],
          ci_text(wilson_ci(x, n)))
    check("table_2", paste0(table_2[i, 1], ", P value versus 10%"),
          table_2[i, "P value versus 10%"], p_text(binom.test(x, n, 0.10)$p.value))
  }
}
versus <- sapply(c(0.2, 0.3, 0.4, 0.5), function(p) p_text(binom.test(34, 52, p)$p.value))
check_text <- function(name, number, recomputed) {
  check(name, number, published_value(name, number), recomputed)
}
check_text("text_2_primary_outcome",
           "Primary outcome versus 20% / 30% / 40% / 50% (exploratory)",
           paste(versus, collapse = " / "))


# Table 3 and overall agreement: kappas ----------------------------------------

# 2 x 2 table from the number of "yes" in each source and the agreement
kappa_from_counts <- function(reported, recorded, agreement, n = 130) {
  both <- (reported + recorded + agreement - n) / 2
  cohen_kappa(matrix(c(both, recorded - both, reported - both,
                       n - reported - recorded + both), 2))
}
table_3 <- published("table_3")
for (i in seq_len(nrow(table_3))) {
  agreement <- count(table_3[i, "Agreement, n (%)"])
  check("table_3", paste0(table_3[i, 1], ", kappa"), sprintf("%.2f", table_3$Kappa[i]),
        number(kappa_from_counts(table_3[i, 2], table_3[i, 3], agreement)$kappa, 2))
  check("table_3", paste0(table_3[i, 1], ", agreement"), table_3[i, "Agreement, n (%)"],
        n_pct(agreement, 130))
}

kappa_text <- function(k) sprintf("%s (%s)", number(k$kappa, 3),
                                  paste(number(k$ci, 3), collapse = " to "))
identified <- cohen_kappa(matrix(c(18, 6, 34, 72), 2))   # at risk / green, identified / not
criterion  <- cohen_kappa(matrix(c(42, 25, 10, 53), 2))  # at risk / green, criterion / none
check_text("text_3_agreement", "At risk versus identified, kappa (95% CI)",
           kappa_text(identified))
check_text("text_3_agreement", "At risk versus identified, observed agreement (%)",
           number(100 * identified$agreement))
check_text("text_3_agreement", "At risk versus identified, PABAK",
           number(identified$pabak, 3))
check_text("text_3_agreement", "At risk versus at least one criterion, kappa (95% CI)",
           kappa_text(criterion))


# Table 4: percentages, comparison and trend -----------------------------------

table_4 <- published("table_4")
for (column in 2:4) {
  x <- count(table_4[[column]])
  check("table_4", names(table_4)[column], paste(table_4[[column]], collapse = " | "),
        paste(n_pct(x, sum(x)), collapse = " | "))
}
check_text("text_4_renal_tests", "With a criterion: complete screening, 95% CI",
           ci_text(wilson_ci(20, 67)))
check_text("text_4_renal_tests",
           "Complete screening, with versus without a criterion (Fisher's exact test)",
           p_text(fisher.test(matrix(c(20, 47, 1, 62), 2))$p.value))
check_text("text_4_renal_tests", "With a criterion and an eGFR: no urine test, 95% CI",
           ci_text(wilson_ci(35, 57)))


# Table S2: Clopper-Pearson intervals ------------------------------------------

accuracy <- published("supplementary_table_2_accuracy")
for (i in seq_len(nrow(accuracy))) {
  fraction <- as.integer(strsplit(accuracy[i, "n/N"], "/")[[1]])
  check("supplementary_table_2", accuracy[i, 1],
        paste(sprintf("%.1f", accuracy[i, 3]), accuracy[i, 4]),
        paste(percent(fraction[1], fraction[2]), ci_text(exact_ci(fraction[1], fraction[2]))))
}


# Table S3: percentages --------------------------------------------------------

feasibility <- filter(published("supplementary_table_3_feasibility"), grepl("/", Value))
for (i in seq_len(nrow(feasibility))) {
  fraction <- as.integer(strsplit(sub(" .*", "", feasibility$Value[i]), "/")[[1]])
  check("supplementary_table_3", feasibility[i, 1], feasibility$Value[i],
        ratio(fraction[1], fraction[2]))
}
satisfaction <- published("supplementary_table_3_patients")
for (i in seq_len(nrow(satisfaction))) {
  check("supplementary_table_3", satisfaction[i, 1], paste(satisfaction[i, 2:5], collapse = " | "),
        paste(n_pct(count(unlist(satisfaction[i, 2:5])), satisfaction$n[i]), collapse = " | "))
}


# Table S5: Wilson intervals and Fisher's exact tests --------------------------

subgroups <- published("supplementary_table_5")
x <- count(subgroups[["Not identified, n (%)"]])
for (i in seq_along(x)) {
  check("supplementary_table_5", subgroups[i, 1],
        paste(subgroups[i, 3], subgroups[i, 4]),
        paste(n_pct(x[i], subgroups$n[i]), ci_text(wilson_ci(x[i], subgroups$n[i]))))
}
for (rows in list(1:3, 4:6, 7:8)) {
  check("supplementary_table_5",
        paste("P value,", subgroups[rows[1], 1], "to", subgroups[max(rows), 1]),
        subgroups[rows[1], 5],
        p_text(fisher.test(cbind(x[rows], subgroups$n[rows] - x[rows]))$p.value))
}


# Result -----------------------------------------------------------------------

print(checks[c("Table", "Result", "Published", "Recomputed", "Agree")], right = FALSE)
cat("\n", sum(checks$Agree), " of ", nrow(checks),
    " published results agree with those recalculated from the published counts.\n", sep = "")
