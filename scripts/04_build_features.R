# Build one feature table per split: one row per person, with the core data
# plus everything from the job, retirement, sport and city files.
# Run from the repo root: Rscript scripts/04_build_features.R
# Output: outputs/features/{learn,test}_features.{rds,csv}
#         (.rds keeps column types; insee_code keeps its leading zeros)
#
# Missing information follows the brief (section 1.2):
#   - information that does NOT EXIST for a person (job of a student,
#     pension of a worker...)  -> categorical columns = "none",
#                                 numeric columns     = NA,
#                                 and the *_info column says "none";
#   - information that exists but is UNKNOWN (unknown working hours,
#     employee with no job detail...) -> NA, *_info column says "missing".
# Nothing is imputed here: imputation belongs in each model's preprocessing,
# inside the resampling loop.
#
# group = employee / other_worker / retired / no_job, used to report
# performance per subgroup. One table serves both a single model and
# per-group models.

source("scripts/00_load_data.R")
out <- "outputs/features"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

codes <- function(name) fread(file.path(data_dir, paste0(name, ".csv")),
                              colClasses = "character")
job_map  <- codes("code_job_description_map")      # N3 -> N2, N1
city_adm <- codes("city_adm")
city_loc <- codes("city_loc")
city_pop <- codes("city_pop")
depts    <- codes("departments")
clubs    <- codes("code_club")

# Diploma as an ordered level (0 = no schooling ... 9 = PhD)
diploma_level <- c(d_1 = 0, d_2 = 1, d_1_1 = 2, d_3 = 2, d_1_2 = 3, d_1_3 = 4,
                   d_1_4 = 5, d_1_5 = 5, d_1_6 = 6, d_1_7 = 7, d_1_8 = 8,
                   d_1_9 = 9)

# Company size code tr_k -> its rank k (bigger k = bigger company)
size_rank <- function(x) as.numeric(sub("^tr_", "", x))

# Fill categorical columns with "none" for persons the info does not exist for
none_fill <- function(d, cols, exists) {
  for (c in cols) set(d, which(!exists), c, "none")
}

build <- function(s) {
  d <- copy(s$main)
  n0 <- nrow(d)

  # ---- Core ----------------------------------------------------------------
  d[, diploma_level := unname(diploma_level[highest_diploma])]
  d[, occupation_n1 := substr(occupation_42, 1, 5)]

  # ---- Job type: every person with a job ---------------------------------
  d <- merge(d, s$employment_type, by = "person_id", all.x = TRUE)
  d[, group := fcase(
    startsWith(employment_type, "ce_1"), "employee",
    startsWith(employment_type, "ce_2"), "other_worker",
    activity_type == "ta_2_1",           "retired",
    default =                            "no_job")]
  d[is.na(employment_type), employment_type := "none"]

  # ---- Job detail: employees only ------------------------------------------
  j <- copy(s$job)
  # Sanity fix: the job type file is more reliable than the job detail file
  # (brief 1.2). When they disagree on CDI / apprenticeship, drop the contract.
  j <- merge(j, s$employment_type, by = "person_id", all.x = TRUE)
  bad <- (j$contract_type == "CDI") != (j$employment_type == "ce_1_6") |
         (j$contract_type == "APP") != (j$employment_type == "ce_1_1")
  j[which(bad), contract_type := NA]
  j[, employment_type := NULL]

  j <- merge(j, job_map[, .(job_description = N3, job_n2 = N2, job_n1 = N1)],
             by = "job_description", all.x = TRUE)
  j[, job_size_rank := size_rank(employee_count)]
  setnames(j, setdiff(names(j), "person_id"),
           paste0("job_", sub("^job_", "", setdiff(names(j), "person_id"))))
  d <- merge(d, j, by = "person_id", all.x = TRUE)

  has_job <- d$person_id %in% s$job$person_id
  d[, job_info := fifelse(has_job, "present",
                  fifelse(group == "employee", "missing", "none"))]
  job_cat <- c("job_economic_sector", "job_contract_type", "job_category",
               "job_working_conditions", "job_employer_type",
               "job_employee_count", "job_description", "job_n2", "job_n1",
               "job_department")
  none_fill(d, job_cat, d$job_info != "none")
  d[, job_log_salary := log(job_salary)]

  # ---- Retirement ----------------------------------------------------------
  d <- merge(d, s$retired_former, by = "person_id", all.x = TRUE)
  d[, former_occupation_n1 := substr(former_occupation_42, 1, 5)]
  d[, years_retired := age - retirement_age]
  d <- merge(d, s$retired_pension, by = "person_id", all.x = TRUE)
  d[, log_retirement_pay := log(retirement_pay)]

  rj <- merge(copy(s$retired_jobs),
              job_map[, .(job_description = N3, job_n2 = N2, job_n1 = N1)],
              by = "job_description", all.x = TRUE)
  rj[, job_size_rank := size_rank(employee_count)]
  setnames(rj, setdiff(names(rj), "person_id"),
           paste0("ret_", setdiff(names(rj), "person_id")))
  d <- merge(d, rj, by = "person_id", all.x = TRUE)

  is_ret <- d$group == "retired"
  d[, retired_info := fcase(
    !is_ret,                                   "none",
    person_id %in% s$retired_jobs$person_id,   "present",
    person_id %in% s$retired_former$person_id, "former_only",
    default =                                  "missing")]
  none_fill(d, c("former_occupation_42", "former_occupation_n1",
                 "former_employment_type"), is_ret)
  ret_cat <- grep("^ret_", names(d), value = TRUE)
  ret_cat <- ret_cat[sapply(d[, ..ret_cat], is.character)]
  # Last-job detail exists only for former employees (ce_1_*). A former
  # independent has none; a former employee without detail is unknown (NA).
  none_fill(d, ret_cat, d$retired_info %in% c("present", "missing") |
                        startsWith(d$former_employment_type, "ce_1"))

  # ---- Sport ---------------------------------------------------------------
  cl <- merge(s$club, clubs[, .(club = Code, club_category = Categorie)],
              by = "club", all.x = TRUE)
  d <- merge(d, cl, by = "person_id", all.x = TRUE)
  d[, is_club_member := !is.na(club)]
  none_fill(d, c("club", "club_category"), d$is_club_member)

  # ---- City ----------------------------------------------------------------
  d <- merge(d, city_adm[, .(insee_code, city_type, department)],
             by = "insee_code", all.x = TRUE)
  d <- merge(d, depts[, .(department, region)], by = "department", all.x = TRUE)
  d <- merge(d, city_pop, by = "insee_code", all.x = TRUE)
  d[, log_city_population := log(as.numeric(city_population))]
  d[, city_population := as.numeric(city_population)]
  d <- merge(d, city_loc, by = "insee_code", all.x = TRUE)
  d[, c("latitude", "longitude", "X", "Y") :=
        lapply(.SD, as.numeric), .SDcols = c("latitude", "longitude", "X", "Y")]

  # Works / worked in another department than the one they live in now
  d[, works_in_home_dept := fifelse(job_info == "present",
        job_department == department, NA)]
  d[, ret_moved := fifelse(retired_info == "present",
        ret_former_department != department, NA)]

  # ---- Checks --------------------------------------------------------------
  stopifnot(nrow(d) == n0, !anyDuplicated(d$person_id),
            !anyNA(d$department), !anyNA(d$latitude),
            !anyNA(d$city_population))
  setcolorder(d, c("person_id", intersect("target", names(d)), "group"))
  setorder(d, person_id)
  d[]
}

for (split in c("learn", "test")) {
  f <- build(get(split))
  saveRDS(f, file.path(out, paste0(split, "_features.rds")))
  fwrite(f, file.path(out, paste0(split, "_features.csv")))
  cat(sprintf("%s: %d persons x %d columns\n", split, nrow(f), ncol(f)))
  print(f[, .N, by = group][order(-N)])
}

# ---- External data: INSEE commune indicators ---------------------------------
# Source: INSEE, "Comparateur de territoires" export (Melodi catalogue,
# geography 2026), file external/comparateur.csv in the data folder.
# Census 2023 (and 2012 for growth), Flores 2024 (establishments),
# Filosofi 2023 (income, poverty; empty when INSEE hides it for small
# communes, CONF_STATUS = C). Tested in CV, not kept in the final model.
# Output: outputs/features/commune_external.rds (one row per commune)
ext <- fread(file.path(data_dir, "external", "comparateur.csv"),
             colClasses = "character")[GEO_OBJECT %in% c("COM", "ARM") & !grepl("XX", GEO)]
ext[, v := as.numeric(OBS_VALUE)]
ext[, key := paste(TAB_MEASURE, TIME_PERIOD, sep = "_")]
w <- dcast(ext, GEO ~ key, value.var = "v", fun.aggregate = sum, fill = NA)
units_50 <- paste0("UNIT_LOC_NUMBER_EMPL_", c("E50T99", "E100T199",
                                               "E200T499", "E_GE500"), "_2024")
com <- w[, .(insee_code = GEO,
  com_density            = POP_2023 / SUP_2023,
  com_pop_growth         = POP_2023 / POP_2012 - 1,
  com_jobs_per_resident  = NBEMP_EMPFORM_2_2023 / POP_AGE_Y15T64_2023,
  com_estab_per_1000     = 1000 * UNIT_LOC_2024 / POP_2023,
  com_share_agri         = UNIT_LOC_ACTIVITY_AZ_2024 / UNIT_LOC_2024,
  com_share_industry     = UNIT_LOC_ACTIVITY_BE_2024 / UNIT_LOC_2024,
  com_share_construction = UNIT_LOC_ACTIVITY_FZ_2024 / UNIT_LOC_2024,
  com_share_services     = UNIT_LOC_ACTIVITY_GU_2024 / UNIT_LOC_2024,
  com_share_public       = UNIT_LOC_ACTIVITY_OQ_2024 / UNIT_LOC_2024,
  com_share_estab_50plus = rowSums(.SD) / UNIT_LOC_2024,
  com_median_income      = MED_SL_2023,
  com_poverty_rate       = PR_MD60_2023,
  com_owner_share        = DWELLINGS_OCS_DW_MAIN_TSH_100_2023 / DWELLINGS_OCS_DW_MAIN_2023,
  com_second_home_share  = DWELLINGS_OCS_DW_SEC_DW_OCC_2023 / DWELLINGS_2023,
  com_vacancy_share      = DWELLINGS_OCS_DW_VAC_2023 / DWELLINGS_2023),
  .SDcols = units_50]
saveRDS(com, file.path(out, "commune_external.rds"))
cat("commune_external:", nrow(com), "communes\n")
