# Builds the submission zip: report.pdf, predictions.csv, estimate.txt at the
# root, plus README, scripts and the project data. Run from the repo root
# last, after all the other scripts, with report.pdf in the repo root.
# Output: ml-project-group-27.zip
dir <- file.path(tempdir(), "ml-project-group-27")
unlink(dir, recursive = TRUE)
dir.create(file.path(dir, "data"), recursive = TRUE)
src <- Sys.getenv("ML27_DATA_DIR", unset = if (dir.exists("data")) "data" else "../project-27-files")
if (!file.exists("report.pdf")) warning("report.pdf missing: zip built without it")
file.copy(c("report.pdf", "README.md", "outputs/models/predictions.csv",
            "outputs/models/estimate.txt")[c(file.exists("report.pdf"), TRUE, TRUE, TRUE)], dir)
file.copy("scripts", dir, recursive = TRUE)
file.copy(list.files(src, "\\.csv$", full.names = TRUE), file.path(dir, "data"))
dir.create(file.path(dir, "data", "external"))  # INSEE commune data (brief 3.3)
file.copy(file.path(src, "external", "comparateur.csv"), file.path(dir, "data", "external"))
out <- file.path(getwd(), "ml-project-group-27.zip")
unlink(out)
old <- setwd(dir)
zip(out, list.files(".", recursive = TRUE))
setwd(old)
cat("Written", out, "\n")
