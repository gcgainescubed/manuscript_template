files <- c("_quarto.yml", list.files(pattern = "\\.qmd$", recursive = TRUE))
out <- unlist(lapply(files, function(f) {
  c(paste0("\n\n==================== FILE: ", f, " ====================\n"), readLines(f, warn = FALSE))
}))
writeLines(out, "combined_manuscript.txt")
