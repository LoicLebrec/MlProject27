# Decision: one model for everyone vs one model per subgroup

> Working notes produced with an AI assistant (Claude). Not report text.

The feature table is the same either way; this choice only affects training.

## One model for everyone

For:
- Uses all 25,024 individuals. Patterns shared by every group (age, sex,
  diploma, city, sport) are learned from the full data.
- Simpler: one tuning run, one cross-validation, one model to explain.
- Boosting and random forests split by group by themselves.

Against:
- Many columns are `"none"` or NA for most persons (salary exists for about
  9,600). Fine for boosting, less so for random forests or linear models.
- One set of meta-parameters for every group.

## One model per group (employee, other worker, retired, no job)

For:
- Each model only sees columns that exist for its group: cleaner answer to
  the report question "what does each model receive".
- Tuning per group.

Against:
- Smaller groups: "other workers" is about 1,400 persons, so overfitting
  and unstable results.
- Shared patterns re-learned on less data.
- 4 tuning runs and 4 cross-validations, combined into one R² estimate.

## Decision

Start with one boosting model on everyone, with `group` as a column. The
report must show results per subgroup anyway; if one group does clearly
worse, add a separate model for that group and compare both with
cross-validation. That comparison fits the oral slide "one decision that
mattered, with the evidence".
