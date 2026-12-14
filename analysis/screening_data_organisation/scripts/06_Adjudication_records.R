# ============================================================
# Script 06: Create corrected adjudication and follow-up workbook
#
# Creates an Excel workbook with two tabs:
# 1. Adjudication: records with different decisions within the
#    same screening source. Screening batch is ignored.
#    One row per record, with Reviewer 1 and Reviewer 2 columns.
# 2. Single-reviewer follow-up: records with exactly one
#    assigned reviewer whose decision is missing or NOT SURE.
#
# Original screening data are not modified.
# ============================================================


# ------------------------------------------------------------
# 1. Load packages
# ------------------------------------------------------------

library(dplyr)
library(tidyr)
library(stringr)
library(openxlsx)


# ------------------------------------------------------------
# 2. Check required objects and columns
# ------------------------------------------------------------

required_objects <- c(
  "internal_screening_master",
  "all_screening_decisions",
  "adjudication_all_reviews"
)

missing_objects <- required_objects[
  !vapply(required_objects, exists, logical(1), inherits = TRUE)
]

if (length(missing_objects) > 0) {
  stop(
    "These objects are missing: ",
    paste(missing_objects, collapse = ", "),
    ". Run the earlier scripts first."
  )
}

required_decision_columns <- c(
  "rec_number",
  "screening_source",
  "screening_batch",
  "reviewer_id",
  "decision"
)

if (!all(required_decision_columns %in% names(all_screening_decisions))) {
  stop("all_screening_decisions is missing required columns.")
}

required_review_columns <- c(
  "rec_number",
  "screening_source",
  "screening_batch",
  "reviewer",
  "decision"
)

if (!all(required_review_columns %in% names(adjudication_all_reviews))) {
  stop("adjudication_all_reviews is missing required columns.")
}


# ------------------------------------------------------------
# 3. Identify genuine adjudication conflicts
# ------------------------------------------------------------
# A conflict is when the same record has more than one distinct
# non-missing decision within the same screening source.
# Screening batch is deliberately ignored.

genuine_conflicts <- adjudication_all_reviews %>%
  mutate(
    decision = na_if(
      str_to_upper(str_trim(as.character(decision))),
      ""
    )
  ) %>%
  filter(!is.na(decision), decision != "NA") %>%
  group_by(rec_number, screening_source) %>%
  summarise(
    n_distinct_decisions = n_distinct(decision),
    .groups = "drop"
  ) %>%
  filter(n_distinct_decisions > 1)


# ------------------------------------------------------------
# 4. Create one-row-per-record adjudication tab
# ------------------------------------------------------------
# Keep the two reviewers' names/IDs and decisions in separate
# columns. If a reviewer has multiple decisions across batches,
# those decisions are combined in their decision cell.

adjudication_long <- adjudication_all_reviews %>%
  semi_join(
    genuine_conflicts,
    by = c("rec_number", "screening_source")
  ) %>%
  mutate(
    decision = na_if(
      str_to_upper(str_trim(as.character(decision))),
      ""
    ),
    reviewer = as.character(reviewer),
    screening_batch = as.character(screening_batch)
  ) %>%
  filter(!is.na(decision), decision != "NA") %>%
  select(
    rec_number,
    screening_source,
    screening_batch,
    reviewer,
    decision
  ) %>%
  distinct()


# Summarise to one row per record/source/reviewer
reviewer_summary <- adjudication_long %>%
  group_by(rec_number, screening_source, reviewer) %>%
  summarise(
    decision = paste(sort(unique(decision)), collapse = "; "),
    screening_batch = paste(
      sort(unique(na.omit(screening_batch))),
      collapse = "; "
    ),
    .groups = "drop"
  )


# Assign Reviewer 1 and Reviewer 2 consistently within each record
reviewer_summary <- reviewer_summary %>%
  group_by(rec_number, screening_source) %>%
  arrange(reviewer, .by_group = TRUE) %>%
  mutate(
    reviewer_number = row_number()
  ) %>%
  ungroup() %>%
  filter(reviewer_number <= 2)


# Put reviewer names/IDs and decisions into separate columns
adjudication_reviewers <- reviewer_summary %>%
  select(
    rec_number,
    screening_source,
    reviewer_number,
    reviewer,
    decision
  ) %>%
  pivot_wider(
    names_from = reviewer_number,
    values_from = c(reviewer, decision),
    names_glue = "{.value}_{reviewer_number}"
  ) %>%
  rename(
    `Reviewer 1` = reviewer_1,
    `Reviewer 1 decision` = decision_1,
    `Reviewer 2` = reviewer_2,
    `Reviewer 2 decision` = decision_2
  )


# Add screening batch information
adjudication_batches <- adjudication_long %>%
  group_by(rec_number, screening_source) %>%
  summarise(
    screening_batch = paste(
      sort(unique(na.omit(screening_batch))),
      collapse = "; "
    ),
    .groups = "drop"
  )


adjudication_sheet <- adjudication_reviewers %>%
  left_join(
    adjudication_batches,
    by = c("rec_number", "screening_source")
  ) %>%
  select(
    rec_number,
    screening_source,
    screening_batch,
    `Reviewer 1`,
    `Reviewer 1 decision`,
    `Reviewer 2`,
    `Reviewer 2 decision`
  ) %>%
  arrange(rec_number, screening_source)


# Check the expected number of unique adjudication records
n_adjudication_records <- n_distinct(adjudication_sheet$rec_number)

if (n_adjudication_records != 44) {
  stop(
    "Expected 44 unique adjudication records, but found ",
    n_adjudication_records,
    ". Check the conflict criteria and source data."
  )
}


# ------------------------------------------------------------
# 5. Internal screening assignments
# ------------------------------------------------------------
# Use reviewer assignment flags, not the workshop Assigned column.

internal_assignments <- internal_screening_master %>%
  select(rec_number, Nisreen, Paula, OJ, Bhargavi) %>%
  pivot_longer(
    cols = c(Nisreen, Paula, OJ, Bhargavi),
    names_to = "reviewer",
    values_to = "assigned"
  ) %>%
  filter(!is.na(assigned), assigned == TRUE) %>%
  transmute(
    rec_number = as.character(rec_number),
    screening_source = "Internal",
    reviewer = as.character(reviewer)
  ) %>%
  distinct()


internal_decisions <- internal_screening_master %>%
  select(
    rec_number,
    Nisreen_include,
    Paula_include,
    OJ_include,
    Bhargavi_include
  ) %>%
  pivot_longer(
    cols = ends_with("_include"),
    names_to = "reviewer",
    values_to = "decision"
  ) %>%
  mutate(
    reviewer = str_remove(reviewer, "_include$"),
    rec_number = as.character(rec_number),
    decision = as.character(decision)
  ) %>%
  transmute(
    rec_number,
    screening_source = "Internal",
    reviewer,
    decision
  )


# ------------------------------------------------------------
# 6. Double and Individual screening assignments/decisions
# ------------------------------------------------------------

other_assignments <- all_screening_decisions %>%
  filter(screening_source %in% c("Double", "Individual")) %>%
  transmute(
    rec_number = as.character(rec_number),
    screening_source = as.character(screening_source),
    reviewer = as.character(reviewer_id)
  ) %>%
  filter(!is.na(reviewer), reviewer != "") %>%
  distinct()


other_decisions <- all_screening_decisions %>%
  filter(screening_source %in% c("Double", "Individual")) %>%
  transmute(
    rec_number = as.character(rec_number),
    screening_source = as.character(screening_source),
    reviewer = as.character(reviewer_id),
    decision = as.character(decision)
  ) %>%
  filter(!is.na(reviewer), reviewer != "") %>%
  distinct()


# ------------------------------------------------------------
# 7. Combine assignments and decisions
# ------------------------------------------------------------

all_assignments <- bind_rows(
  internal_assignments,
  other_assignments
) %>%
  distinct(rec_number, screening_source, reviewer)


all_decisions <- bind_rows(
  internal_decisions,
  other_decisions
) %>%
  distinct(rec_number, screening_source, reviewer, decision)


assignment_counts <- all_assignments %>%
  group_by(rec_number, screening_source) %>%
  summarise(
    number_assigned_reviewers = n_distinct(reviewer),
    assigned_reviewers = paste(sort(unique(reviewer)), collapse = "; "),
    .groups = "drop"
  )


# ------------------------------------------------------------
# 8. Select single-reviewer follow-up records
# ------------------------------------------------------------
# Include records with exactly one assigned reviewer whose
# decision is missing or NOT SURE.

single_reviewer_followup <- all_assignments %>%
  inner_join(
    assignment_counts %>%
      filter(number_assigned_reviewers == 1),
    by = c("rec_number", "screening_source")
  ) %>%
  left_join(
    all_decisions,
    by = c("rec_number", "screening_source", "reviewer")
  ) %>%
  filter(
    is.na(decision) |
      str_to_upper(str_trim(decision)) == "NOT SURE"
  ) %>%
  mutate(
    decision_category = if_else(
      is.na(decision),
      "NA - no decision recorded",
      "NOT SURE"
    )
  ) %>%
  select(
    rec_number,
    screening_source,
    reviewer,
    decision,
    decision_category,
    assigned_reviewers
  ) %>%
  distinct()


# ------------------------------------------------------------
# 9. Check that the two tabs do not overlap by record number
# ------------------------------------------------------------

overlap_records <- intersect(
  unique(as.character(adjudication_sheet$rec_number)),
  unique(as.character(single_reviewer_followup$rec_number))
)

if (length(overlap_records) > 0) {
  stop(
    "The Adjudication and Single-reviewer follow-up tabs overlap. ",
    "Overlapping record numbers: ",
    paste(overlap_records, collapse = ", ")
  )
}


# ------------------------------------------------------------
# 10. Create and save the Excel workbook in data_processed
# ------------------------------------------------------------

output_dir <- file.path(getwd(), "data_processed")

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

output_file <- file.path(
  output_dir,
  "06_adjudication_sheet_corrected.xlsx"
)

wb <- createWorkbook()

addWorksheet(wb, "Adjudication")
writeData(wb, "Adjudication", adjudication_sheet)

addWorksheet(wb, "Single-reviewer follow-up")
writeData(wb, "Single-reviewer follow-up", single_reviewer_followup)

saveWorkbook(
  wb,
  file = output_file,
  overwrite = TRUE
)


# ------------------------------------------------------------
# 11. Print summary
# ------------------------------------------------------------

cat("\nWorkbook saved to:\n", output_file, "\n")
cat("\nUnique adjudication records:", n_adjudication_records, "\n")
cat(
  "Single-reviewer follow-up rows:",
  nrow(single_reviewer_followup),
  "\n"
)
cat(
  "Unique follow-up records:",
  n_distinct(single_reviewer_followup$rec_number),
  "\n"
)
cat("Overlap between tabs:", length(overlap_records), "\n")
