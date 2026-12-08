# Score prerequisite pathways using historical course difficulty
# Run from the original project root; this does not change the V3 audit.

input_audit <- "output/tables/rq4_full_audit_shared.csv"
input_grades <- "output/tables/rq4_historical_course_grades.csv"
out_dir <- "output/tables"

if (!file.exists(input_audit)) stop("Missing: ", input_audit)
if (!file.exists(input_grades)) stop("Missing: ", input_grades)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

audit <- read.csv(input_audit, stringsAsFactors = FALSE, check.names = FALSE)
grades <- read.csv(input_grades, stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(all(c("Course", "Original_Requirement", "Generated_Pathways") %in% names(audit)))
stopifnot(all(c("Course", "Difficulty_Score", "Historical_Median_Est",
                "Years_Used", "Sessions_Used", "Students_Included", "Data_Status") %in% names(grades)))
if (anyDuplicated(audit$Course)) stop("Duplicate target courses in V3 audit")
if (anyDuplicated(grades$Course)) stop("Duplicate prerequisite codes in historical grade CSV")

# Parse the original V3 pathways, preserving branch labels.
extract_paths <- function(target, description, text) {
  if (is.na(text) || !nzchar(trimws(text))) return(NULL)
  parts <- strsplit(text, "\\s*\\|\\s*", perl = TRUE)[[1]]
  rows <- lapply(parts, function(p) {
    p <- trimws(p)
    branch <- if (grepl("^B[0-9]+:", p)) sub("^\\s*(B[0-9]+):.*$", "\\1", p) else "Unspecified"
    p <- sub("^\\s*B[0-9]+:\\s*", "", p)
    courses <- sort(unique(trimws(strsplit(p, "\\s*\\+\\s*", perl = TRUE)[[1]])))
    courses <- courses[nzchar(courses)]
    if (!length(courses)) return(NULL)
    if (any(!grepl("^[A-Z]{2,5} [0-9]{3}[A-Z]?$", courses)))
      stop("Invalid course in pathway for ", target, ": ", p)
    data.frame(Target_Course = target, Original_Requirement = description,
               Branch = branch, Prerequisites = paste(courses, collapse = " + "),
               Number_of_Courses = length(courses), stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}

expanded <- Filter(Negate(is.null), lapply(seq_len(nrow(audit)), function(i) {
  extract_paths(audit$Course[i], audit$Original_Requirement[i], audit$Generated_Pathways[i])
}))
if (!length(expanded)) stop("No valid pathways found")
paths <- do.call(rbind, expanded)

# The same course set may occur in more than one branch (e.g. EESC 312).
# Keep each distinct course set once and retain all source branch labels.
keys <- paste(paths$Target_Course, paths$Prerequisites, sep = " || ")
unique_keys <- unique(keys)
unique_paths <- lapply(unique_keys, function(k) {
  x <- paths[keys == k, , drop = FALSE]
  row <- x[1, , drop = FALSE]
  row$Branches <- paste(unique(x$Branch), collapse = ", ")
  row$Duplicate_Branch_Rows <- nrow(x) - 1L
  row$Branch <- NULL
  row
})
paths <- do.call(rbind, unique_paths)
paths <- paths[order(paths$Target_Course, paths$Prerequisites), , drop = FALSE]
rownames(paths) <- NULL

# Score only pathways where every prerequisite has a usable historical score.
score_path <- function(path) {
  courses <- trimws(strsplit(path, " + ", fixed = TRUE)[[1]])
  idx <- match(courses, grades$Course)
  scores <- grades$Difficulty_Score[idx]
  valid <- !is.na(scores) & is.finite(scores)
  missing <- courses[!valid]
  n_good <- sum(valid)
  complete <- n_good == length(courses)
  used_years <- grades$Years_Used[idx][valid]
  used_sessions <- grades$Sessions_Used[idx][valid]
  data.frame(
    Prerequisites_With_Scores = n_good,
    Coverage_Percent = round(100 * n_good / length(courses), 1),
    Missing_Prerequisites = paste(missing, collapse = ", "),
    Score_Status = if (complete) "complete" else "incomplete_missing_grades",
    Average_Difficulty = if (complete) round(mean(scores), 4) else NA_real_,
    Average_Historical_Median = if (complete) round(mean(grades$Historical_Median_Est[idx]), 4) else NA_real_,
    Min_Years_Used = if (n_good) min(used_years) else NA_integer_,
    Min_Sessions_Used = if (n_good) min(used_sessions) else NA_integer_,
    stringsAsFactors = FALSE
  )
}
scored <- do.call(rbind, lapply(paths$Prerequisites, score_path))
paths <- cbind(paths, scored)

# A reminder to check restrictions separately, NOT an eligibility determination.
paths$Restriction_Review_Required <- grepl(
  "standing|permission|consent|at least|minimum|grade|score|credit|program|co-requisite|corequisite|concurrent",
  paths$Original_Requirement, ignore.case = TRUE
)

# Rank complete pathways within each target, with ties sharing the same rank.
# Keep incomplete pathways in the CSV with NA rank.
paths$Rank_Within_Target <- NA_integer_
paths$Is_Lowest_Observed_Difficulty <- FALSE
for (target in unique(paths$Target_Course)) {
  j <- which(paths$Target_Course == target & paths$Score_Status == "complete")
  if (!length(j)) next
  values <- paths$Average_Difficulty[j]
  paths$Rank_Within_Target[j] <- rank(values, ties.method = "min")
  paths$Is_Lowest_Observed_Difficulty[j] <- values == min(values)
}

# Assign stable pathway IDs after normalizing and deduplicating sets.
paths$Pathway_ID <- rep(NA_character_, nrow(paths))
for (target in unique(paths$Target_Course)) {
  j <- which(paths$Target_Course == target)
  paths$Pathway_ID[j] <- sprintf("P%03d", seq_along(j))
}
paths <- paths[, c("Target_Course", "Pathway_ID", "Branches", "Prerequisites",
                   "Number_of_Courses", "Prerequisites_With_Scores", "Coverage_Percent",
                   "Missing_Prerequisites", "Score_Status", "Average_Difficulty",
                   "Average_Historical_Median", "Rank_Within_Target",
                   "Is_Lowest_Observed_Difficulty", "Min_Years_Used", "Min_Sessions_Used",
                   "Restriction_Review_Required", "Duplicate_Branch_Rows", "Original_Requirement")]

write.csv(paths, file.path(out_dir, "rq4_pathway_difficulty_shared.csv"), row.names = FALSE, na = "")


# Summary for checking coverage before interpretation.
summary <- do.call(rbind, lapply(split(paths, paths$Target_Course), function(z) {
  complete <- z$Score_Status == "complete"
  data.frame(Target_Course = z$Target_Course[1],
             Total_Pathways = nrow(z), Complete_Pathways = sum(complete),
             Incomplete_Pathways = sum(!complete),
             Best_Difficulty = if (any(complete)) min(z$Average_Difficulty[complete]) else NA_real_,
             Tied_Best_Pathways = sum(z$Is_Lowest_Observed_Difficulty),
             All_Pathways_Complete = all(complete), stringsAsFactors = FALSE)
}))
summary <- summary[order(summary$Target_Course), ]
write.csv(summary, file.path(out_dir, "rq4_pathway_coverage_summary_shared.csv"), row.names = FALSE, na = "")

cat("Target courses:", nrow(summary), "\n")
cat("Unique pathways:", nrow(paths), "\n")
cat("Complete scored pathways:", sum(paths$Score_Status == "complete"), "\n")
cat("Incomplete pathways:", sum(paths$Score_Status != "complete"), "\n")
cat("Targets with >=1 complete pathway:", sum(summary$Complete_Pathways > 0), "\n")
cat("Duplicate branch-path rows removed:", sum(paths$Duplicate_Branch_Rows), "\n")
cat("Saved:", file.path(out_dir, "rq4_pathway_difficulty_shared.csv"), "\n")
cat("Saved:", file.path(out_dir, "rq4_pathway_coverage_summary_shared.csv"), "\n")
