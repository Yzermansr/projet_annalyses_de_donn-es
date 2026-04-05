args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args) >= 1) args[1] else "html"

library(rmarkdown)

cmd <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", cmd[grep("^--file=", cmd)])
script_dir <- if (length(file_arg) >= 1) dirname(normalizePath(file_arg[1])) else getwd()
setwd(script_dir)

input <- "spotify_projet.Rmd"

if (out == "html") {
  render(input, output_format = "html_document", quiet = TRUE)
} else if (out == "pdf") {
  render(input, output_format = "pdf_document", quiet = TRUE)
} else if (out == "tex") {
  render(input, output_format = "latex_document", quiet = TRUE)
} else {
  stop("Usage: Rscript render_spotify_projet.R [html|tex|pdf]")
}
