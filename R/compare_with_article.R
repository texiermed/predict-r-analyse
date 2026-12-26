# Compares the results written to output/ with the values printed in the article
# (published_results/), cell by cell. This makes sense only with the study data.

source(here::here("R", "functions.R"))

read_cells <- function(folder, file) {
  as.matrix(read.csv(here(folder, file), header = FALSE, colClasses = "character",
                     fileEncoding = "UTF-8", na.strings = character()))
}

compare_file <- function(file) {
  article <- read_cells("published_results", file)
  result  <- read_cells("output", file)
  if (!identical(dim(article), dim(result))) {
    return(data.frame(file, row = "whole table", column = "size",
                      article = paste(dim(article), collapse = " x "),
                      result = paste(dim(result), collapse = " x ")))
  }
  cell <- which(article != result, arr.ind = TRUE)
  data.frame(file = rep(file, nrow(cell)),
             row = article[cell[, "row"], 1],
             column = article[1, cell[, "col"]],
             article = article[cell],
             result = result[cell])
}

if (has_study_data) {
  files <- list.files(here("published_results"), pattern = "\\.csv$")
  differences <- bind_rows(lapply(files, compare_file))
  n_cells <- sum(sapply(files, function(f) length(read_cells("published_results", f))))

  if (nrow(differences) == 0) {
    cat("\nAll ", n_cells, " cells of the ", length(files),
        " published files are identical to the results above.\n", sep = "")
  } else {
    cat("\n", nrow(differences), " of ", n_cells, " cells differ from the article:\n", sep = "")
    with(differences, cat(sprintf("  %s, %s, %s: article %s, here %s\n",
                                  file, row, column, article, result), sep = ""))
  }
} else {
  cat("\nFictitious patients were used: no comparison with the article.\n")
}
