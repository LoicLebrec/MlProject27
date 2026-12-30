# Load all data files. Everything is read as text first so codes keep their
# leading zeros (insee_code "01001", department "01"), then numeric columns
# are converted. Run scripts from the repo root. Data files go in data/
# (fallback: ../project-27-files, or set ML27_DATA_DIR).

suppressPackageStartupMessages(library(data.table))

data_dir <- Sys.getenv("ML27_DATA_DIR",
                       unset = if (dir.exists("data")) "data" else "../project-27-files")

read_csv <- function(name) {
  d <- fread(file.path(data_dir, paste0(name, ".csv")),
             colClasses = "character", na.strings = c("NA", ""))
  num <- intersect(names(d), c("person_id", "age", "target", "salary",
                               "working_hours", "retirement_age",
                               "retirement_pay"))
  d[, (num) := lapply(.SD, as.numeric), .SDcols = num]
  if ("is_student" %in% names(d)) d[, is_student := as.logical(is_student)]
  d[]
}

load_split <- function(split) {
  p <- paste0(split, "_dataset")
  list(main            = read_csv(p),
       employment_type = read_csv(paste0(p, "_employment_type")),
       job             = read_csv(paste0(p, "_job")),
       retired_former  = read_csv(paste0(p, "_retired_former")),
       retired_jobs    = read_csv(paste0(p, "_retired_jobs")),
       retired_pension = read_csv(paste0(p, "_retired_pension")),
       club            = read_csv(paste0(p, "_club")))
}

# Translate codes into readable names, using code_<variable>.csv
# e.g. label(c("ta_1_1", "ta_2_1"), "activity_type")
#      -> "Actifs ayant un emploi...", "Retraités ou préretraités"
label <- function(x, variable) {
  codes <- fread(file.path(data_dir, paste0("code_", variable, ".csv")))
  codes[["Libellé"]][match(x, codes$Code)]
}

learn <- load_split("learn")
test  <- load_split("test")
