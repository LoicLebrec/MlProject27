# Sanity checks: is the data consistent? (project brief, section 1.2)
#
# Each line printed is a rule the data should follow, then:
#   OK            -> every row follows the rule
#   N problems    -> N persons break it (details in outputs/sanity_problems.csv)
# Nothing is modified here.
# Run: Rscript scripts/02_sanity_checks.R

source("scripts/00_load_data.R")
dir.create("outputs", showWarnings = FALSE)

check <- function(rule, bad) {
  result <- if (nrow(bad) == 0) "OK" else paste(nrow(bad), "problems")
  cat(sprintf("  %-62s %s\n", rule, result))
}

city <- fread(file.path(data_dir, "city_adm.csv"), colClasses = "character")
problems <- list()

for (s in c("learn", "test")) {
  d <- get(s)
  main <- d$main
  cat("\n=====", toupper(s), "set =====\n")

  cat("\nEach person appears once, and only if they exist in the main file:\n")
  for (f in names(d)) {
    check(paste0(f, ": no person listed twice"), d[[f]][duplicated(person_id)])
    if (f != "main") {
      check(paste0(f, ": every person exists in main file"),
            d[[f]][!person_id %in% main$person_id])
    }
  }

  cat("\nValues are plausible:\n")
  check("city code (insee_code) is a known city",
        main[!insee_code %in% city$insee_code])
  check("age is between 0 and 120", main[age < 0 | age > 120])
  check("salary is positive", d$job[salary <= 0])
  check("retired before current age",
        merge(d$retired_former, main, by = "person_id")[retirement_age > age])

  cat("\nPeople are in the right files:\n")
  employed <- main[activity_type == "ta_1_1", person_id]
  retired  <- main[activity_type == "ta_2_1", person_id]
  check("job type file: only employed people",
        d$employment_type[!person_id %in% employed])
  check("job detail file: only people with a job type",
        d$job[!person_id %in% d$employment_type$person_id])
  check("retirement file: only retired people",
        d$retired_former[!person_id %in% retired])
  check("retired job file: only people in the retirement file",
        d$retired_jobs[!person_id %in% d$retired_former$person_id])

  # The job type file (employment_type) and the job detail file
  # (contract_type) both describe the contract. They must agree:
  #   permanent job (ce_1_6)  <-> CDI contract
  #   apprentice    (ce_1_1)  <-> apprenticeship contract (APP)
  cat("\nJob detail file agrees with job type file:\n")
  j <- merge(d$job, d$employment_type, by = "person_id")
  bad <- j[(contract_type == "CDI") != (employment_type == "ce_1_6") |
           (contract_type == "APP") != (employment_type == "ce_1_1")]
  check("contract type matches job type (CDI / apprentice)", bad)

  if (nrow(bad) > 0) {
    problems[[s]] <- bad[, .(
      dataset   = s,
      person_id,
      problem   = "contract in job detail file contradicts job type file",
      job_type_file_says   = label(employment_type, "employment_type"),
      job_detail_file_says = label(contract_type, "contract_type"),
      fix = "trust job type file (more reliable, see brief 1.2)")]
  }
}

fwrite(rbindlist(problems), "outputs/sanity_problems.csv")
cat("\nDetails of each problem: outputs/sanity_problems.csv\n")
