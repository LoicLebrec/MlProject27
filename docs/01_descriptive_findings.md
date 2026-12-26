# Descriptive findings (learn set)

> Working notes produced with an AI assistant (Claude). Not report text: the
> brief forbids AI-written report content.

Figures: `Rscript scripts/03_descriptive_plots.R` -> `outputs/figures/`
(target, age pyramid, map). The other findings below came from an earlier,
longer version of that script that was trimmed to these three plots.

## The target

- Undisclosed on purpose. The brief (section 1) only says it is "an
  undisclosed characteristic related to the socio-economic status".
- Regression task, scored by R² on the test set.
- Range 7.3 to 494, median 45, mean 51. Most persons between 26 and 82
  (10th to 90th percentile).
- Right-skewed (long tail of a few large values). Consequences:
  - the brief asks for the predicted-vs-actual plot on log scales if the
    target is skewed;
  - modelling `log(target)` is worth testing.

## Who is in the data

- 25,024 individuals, 52% female, ages 15 to 90+.

## Links with the target (one variable at a time)

Medians, compared group by group. These are not controlled for each other
(e.g. club members may also be younger), so check them in a model.

- **Age and sex:** highest for teens, flat through working life, falls
  after 70. Men above women from about 25.
- **Activity:** students clearly highest; other groups close to the overall
  median.
- **Diploma:** not monotonic; Bac général is the highest group.
- **Socio-professional category:** executives and farmers highest,
  clerical & service workers lowest.
- **Household:** women living alone clearly lowest.
- **Salary (employees):** weak link, correlation of logs 0.19.
- **Retirement pay:** U-shaped, lowest around 15K; correlation of logs 0.32.
- **Sports club:** strongest signal found. Olympic federation members
  median about 75 vs 43 for non-members. "Sport et handicap" group has only
  31 persons.
- **Geography (city map):** no obvious regional pattern.

## Missing values in the job files

- At most 6.9% missing (`employer_type`, retired persons' last job).
- Current job file: `employer_type` 3.5%, `employee_count` 2.9%,
  `job_department` 0.2%, `working_hours` < 0.1%.

## Reminder from the brief

Exploratory analysis goes in the report only if it served the model, and the
report must say how (e.g. a plot that motivated a feature or a grouping).
