# Feature table

> Working notes produced with an AI assistant (Claude). Not report text.

Build: `Rscript scripts/04_build_features.R`
Output: `outputs/features/{learn,test}_features.{rds,csv}`. Load the `.rds`
in R: it keeps column types and the leading zeros of `insee_code`.

One row per person, core data plus all the other files.

| Split | Persons | Columns |
|-------|---------|---------|
| learn | 25,024 | 64 (with `target`) |
| test  | 75,070 | 63 |

Groups (learn): 10,645 employees, 6,781 retired, 6,183 no job,
1,415 other workers.

## Column blocks

- **Core:** original columns + `diploma_level` (0 to 9) + `occupation_n1`
  (first level of `occupation_42`) + `group`.
- **Job** (`job_*`): salary (raw and log), hours, sector, contract, job
  groups N1/N2 (from `code_job_description_map.csv`), company size rank,
  `works_in_home_dept`.
- **Retired:** retirement age, years retired, pension (raw and log), former
  job type and occupation, last-job detail (`ret_*`), `ret_moved`.
- **Sport:** `club`, `club_category`, `is_club_member`.
- **City:** population (raw and log), city type, department, region,
  latitude/longitude, Lambert X/Y.

## Missing information (brief section 1.2)

| Case | Example | Categorical | Numeric |
|------|---------|-------------|---------|
| Does not exist for the person | job of a student | `"none"` | NA |
| Exists but unknown | employee with no job detail | NA | NA |

`job_info` and `retired_info` say which case applies:

- `job_info`: `present` (9,658), `missing` (987 employees with no detail),
  `none` (everyone else).
- `retired_info`: `present` (5,632), `former_only` (1,026: job type known,
  no last-job detail, mostly former self-employed), `missing` (123: nothing
  known), `none` (not retired).

Nothing is imputed in the script: imputation belongs in each model's
preprocessing, inside the resampling loop.

## Choices made while building

- Job type file and job detail file disagree on the contract (CDI /
  apprenticeship): contract set to NA, since the job type file is more
  reliable (brief 1.2). 4 persons in learn.
- The 1,026 `former_only` retirees have no pension in the pension file.
  Pension left NA for them.
- 7 retired former employees with no last-job detail: coded NA (unknown),
  not `"none"`.
- `diploma_level` order is a judgement call on the French categories
  (e.g. CEP at the same level as "no diploma, collège or more"). Edit at the
  top of the script.
