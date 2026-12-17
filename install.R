# Install the R packages the admin dashboard and the student portal need.
#
#   Rscript install.R
#
# Everything comes from CRAN. Already-installed packages are skipped, so it is
# safe to re-run after pulling changes.

pkgs <- c(
  "shiny", "shinydashboard", "tidyverse", "DT", "shinyWidgets",
  "blastula", "shinyjs", "plotly", "rmarkdown", "knitr",
  "kableExtra", "twilio"
)

installed <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
missing <- pkgs[!installed]

if (!length(missing)) {
  cat("All", length(pkgs), "R packages are already installed.\n")
} else {
  cat("Installing", length(missing), "package(s):", paste(missing, collapse = ", "), "\n")
  install.packages(missing, repos = "https://cloud.r-project.org")
  still <- missing[!vapply(missing, requireNamespace, logical(1), quietly = TRUE)]
  if (length(still)) {
    cat("These did not install:", paste(still, collapse = ", "), "\n")
    quit(status = 1)
  }
  cat("Done.\n")
}
