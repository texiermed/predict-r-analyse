# Runs the whole analysis, from the root of the project: source("run_all.R")
#
# Without the study data, the scripts use the fictitious patients of
# example_data/. Results are printed and written to output/.

packages <- c("dplyr", "here", "readxl")
to_install <- packages[!sapply(packages, requireNamespace, quietly = TRUE)]
if (length(to_install) > 0) {
  stop("Please install these packages first: ", paste(to_install, collapse = ", "))
}

scripts <- c(
  "1_participants.R",
  "2_primary_outcome.R",
  "3_agreement.R",
  "4_renal_tests.R",
  "5_diagnostic_accuracy.R",
  "6_feasibility_acceptability.R",
  "check_from_counts.R",
  "compare_with_article.R"
)
for (script in scripts) {
  cat("\n\n", strrep("=", 80), "\n", script, "\n", strrep("=", 80), "\n", sep = "")
  source(here::here("R", script), local = new.env())
}
