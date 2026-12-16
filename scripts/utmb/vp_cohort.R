# Cohort of adult burn patients for a study of vasopressor use in the de-identified UTMB Epic
# Caboodle data (run scripts/utmb/deid_utmb.R first; the raw extract is refused). Applies the
# exclusion steps one by one, reports the patient flow and describes vasopressor infusions in the
# final cohort. Steps: burn record in window, index at 20% or more, adults, acute inpatient
# admission (starting near the index date, or a stay containing it, or ED death), not a transfer,
# no vasopressor in the 30 days before the episode start, and a medication record during the
# admission.
#
# Usage (from any working directory):
#   Rscript scripts/utmb/vp_cohort.R [--data <folder>] [--label <text>]
#                                    [--window-pad-days <n>]
#   --data   data folder of a de-identified run in output/utmb (made by deid_utmb.R); default the
#            newest valid run. The raw extract is refused. A relative path is resolved against
#            the project folder, not the working directory.
#   --label  optional text added to the run folder name
#   --window-pad-days  non-negative whole number of days added to both ends of the index window
#            2015-01-01 to 2023-12-31; default 30, for de-identified data whose dates were
#            shifted. The summary states the effective window.
#
# Reads:  demographics, diagnoses, encounters, hospital_admissions, ed_visits and
#         medication_administrations (selected columns only) in the data folder, and the
#         functions in R/ and R/utmb/.
# Writes: output/utmb/vp_cohort_<YYYYmmdd_HHMMSS>[_<label>]/ with cohort_flow.csv,
#         exclusion_breakdown.csv, vasopressor_summary.csv, figures/, summary.txt, cohort.csv and
#         excluded_patients.csv. The last two are PATIENT-LEVEL: do not share them.
#         Writes only when the project folder is confirmed by PROJECT_VERSION.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_arg) == 0) {
  stop("Run this file with Rscript so its location is known.", call. = FALSE)
}
script_dir <- dirname(normalizePath(sub("^--file=", "", script_arg[1]), winslash = "/"))
project_root <- dirname(dirname(script_dir))
if (basename(script_dir) != "utmb" || basename(dirname(script_dir)) != "scripts") {
  stop("This script must sit in scripts/utmb of the project.", call. = FALSE)
}

for (f in list.files(file.path(project_root, "R"), pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}
if (!is_project_root(project_root)) {
  stop("Project folder not confirmed by PROJECT_VERSION. Nothing was done.", call. = FALSE)
}
for (f in list.files(file.path(project_root, "R", "utmb"), pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}
activate_project_renv(project_root, packages = c("data.table", "ggplot2"))

args <- commandArgs(trailingOnly = TRUE)
usage <- paste0("Usage: vp_cohort.R [--data <folder>] [--label <text>]",
                " [--window-pad-days <n>]")
take_option <- function(args, flag) {
  at <- which(args == flag)
  if (length(at) == 0) return(list(value = NULL, args = args))
  if (length(at) != 1 || at == length(args)) stop(usage, call. = FALSE)
  list(value = args[at + 1], args = args[-c(at, at + 1)])
}
opt <- take_option(args, "--data")
data_dir <- opt$value
opt <- take_option(opt$args, "--label")
label <- opt$value
opt <- take_option(opt$args, "--window-pad-days")
window_pad_days <- if (is.null(opt$value)) {
  30L
} else {
  tryCatch(parse_window_pad_days(opt$value),
           error = function(e) stop(conditionMessage(e), "\n", usage, call. = FALSE))
}
if (length(opt$args) > 0) stop(usage, call. = FALSE)
data_dir <- resolve_utmb_deid_data(project_root, data_dir)
cat("Data: ", data_dir, "\n", sep = "")

run_utmb_vp_cohort(data_dir, project_root, label = label, window_pad_days = window_pad_days)
