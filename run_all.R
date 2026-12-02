# run_all.R
# Reproduces every table and figure. Run from the project root:
#   Rscript run_all.R
# Required packages: lavaan, psych, ggplot2

stopifnot(file.exists(file.path("data", "raw", "VIQT_data.csv.gz")))
dir.create(file.path("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("outputs", "figures"), recursive = TRUE, showWarnings = FALSE)

suppressPackageStartupMessages({
  library(lavaan)
  library(psych)
  library(ggplot2)
})
set.seed(20261202)

# Warnings are collected and tallied at the end rather than lost.
warn_log <- character(0)
for (f in sprintf("R/%s", c("01_clean.R", "02_descriptives.R", "03_irt.R",
                            "04_dif.R", "05_dont_know.R"))) {
  cat("\n==== ", f, " ====\n", sep = "")
  withCallingHandlers(source(f, echo = FALSE),
    warning = function(w) {
      warn_log <<- c(warn_log, paste0(f, ": ", substr(conditionMessage(w), 1, 120)))
      invokeRestart("muffleWarning")
    })
}
cat("\nWarnings raised:\n")
print(table(warn_log))
writeLines(capture.output(sessionInfo()), file.path("outputs", "sessionInfo.txt"))
cat("\nDone.\n")
