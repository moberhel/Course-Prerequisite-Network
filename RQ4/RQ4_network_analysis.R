# RQ4: generate and validate immediate prerequisite pathways using the shared parser
# Run from the project root, on a branch containing Brenden's merged PR #12.
# This file does NOT overwrite the manually validated V3 data or restrictions.

source("R/00_load_network.R")
source("R/01_requirements.R")

course_data <- load_course_data()
courses <- course_data$nodes
req <- build_requirement_clauses(course_data)

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

# Use the same scope as the validated V3 analysis.
science_subjects <- c(
  "ASTR", "BIOC", "BIOL", "CHEM", "COSC", "DATA",
  "EESC", "MATH", "PHYS", "STAT", "SCIE", "FWSC"
)
science_upper <- subset(
  courses,
  subject %in% science_subjects & level >= 300 &
    tolower(as.character(in_current_calendar)) == "true"
)

# Count choices both within AND-connected clauses and between complete branches.
has_alternatives <- function(code) {
  common <- course_clauses(req, code)
  alternatives <- course_branches(req, code)
  if (length(alternatives) > 1L) return(TRUE)
  all_clauses <- c(common, unlist(alternatives, recursive = FALSE))
  any(vapply(all_clauses, function(cl) length(cl$sources) > cl$k, logical(1)))
}

candidates <- science_upper[vapply(
  science_upper$course, has_alternatives, logical(1)
), , drop = FALSE]

# Expand one AND-connected set of clauses; a clause needs k of its sources.
# Keep duplicate course sets from different branches as separate rows.
expand_clauses <- function(clauses, max_paths = 10000L) {
  paths <- list(character(0))
  for (cl in clauses) {
    choices <- combn(unique(as.character(cl$sources)), as.integer(cl$k),
                     simplify = FALSE)
    if (length(choices) == 0L) stop("Requirement clause has no valid choices")
    if (length(paths) * length(choices) > max_paths) {
      stop("Pathway expansion exceeded max_paths; increase limit after review")
    }
    next_paths <- list()
    for (p in paths) for (o in choices) {
      next_paths[[length(next_paths) + 1L]] <- sort(unique(c(p, o)))
    }
    keys <- vapply(next_paths, paste, collapse = "|", FUN.VALUE = character(1))
    paths <- next_paths[!duplicated(keys)]
  }
  paths
}

# Shared parser: common clauses must be satisfied, plus ONE whole branch.
get_shared_branches <- function(code) {
  common <- course_clauses(req, code)
  alternatives <- course_branches(req, code)
  if (length(alternatives) == 0L) return(list(common))
  lapply(alternatives, function(b) c(common, b))
}

# Normalize a course set so order is not significant during comparison.
normalize_path <- function(x) {
  if (is.na(x) || !nzchar(trimws(x))) return("")
  parts <- trimws(strsplit(x, "+", fixed = TRUE)[[1]])
  paste(sort(unique(parts[nzchar(parts)])), collapse = " + ")
}

# Read original V3 results as independent validation references.
original_audit <- read.csv("RQ4/rq4_full_audit_v3.csv",
                           stringsAsFactors = FALSE, check.names = FALSE)
original_pathways <- read.csv("output/tables/rq4_pathways_v3.csv",
                             stringsAsFactors = FALSE, check.names = FALSE)
needed_audit <- c("Course", "Generated_Pathways", "Original_Requirement")
needed_pathways <- c("target_course", "prerequisites", "additional_requirement")
stopifnot(all(needed_audit %in% names(original_audit)))
stopifnot(all(needed_pathways %in% names(original_pathways)))

# If the new parser discovers a different set of targets, review before exporting.
if (length(unique(candidates$course)) != 98L ||
    !setequal(candidates$course, original_audit$Course)) {
  cat("New targets:", paste(setdiff(candidates$course, original_audit$Course), collapse = ", "), "\n")
  cat("Missing targets:", paste(setdiff(original_audit$Course, candidates$course), collapse = ", "), "\n")
  stop("Shared-parser candidate selection differs from validated V3; no files written")
}

# Generate all branch-labelled pathway rows, preserving branch distinction.
all_rows <- list()
for (code in candidates$course) {
  branches <- get_shared_branches(code)
  for (b in seq_along(branches)) {
    choices <- expand_clauses(branches[[b]])
    for (i in seq_along(choices)) {
      all_rows[[length(all_rows) + 1L]] <- data.frame(
        target_course = code,
        branch_id = b,
        option_id = i,
        prerequisites = paste(choices[[i]], collapse = " + "),
        number_of_courses = length(choices[[i]]),
        additional_requirement = "",
        review_status = "Shared parser - matched against V3",
        stringsAsFactors = FALSE
      )
    }
  }
}
pathways <- do.call(rbind, all_rows)

# Compare course sets for EVERY target with the independently reviewed V3 audit.
audit_paths <- function(value) {
  if (is.na(value) || !nzchar(value)) return(character(0))
  pieces <- strsplit(value, " | ", fixed = TRUE)[[1]]
  pieces <- sub("^B[0-9]+:[[:space:]]*", "", pieces)
  sort(unique(vapply(pieces, normalize_path, character(1))))
}
comparison_rows <- lapply(original_audit$Course, function(code) {
  old <- audit_paths(original_audit$Generated_Pathways[original_audit$Course == code][1])
  current <- sort(unique(vapply(
    pathways$prerequisites[pathways$target_course == code],
    normalize_path, character(1)
  )))
  data.frame(
    Course = code, V3_Count = length(old), Shared_Count = length(current),
    Exact_Match = identical(old, current),
    Missing_Count = length(setdiff(old, current)),
    Extra_Count = length(setdiff(current, old)),
    Missing = paste(setdiff(old, current), collapse = " | "),
    Extra = paste(setdiff(current, old), collapse = " | "),
    stringsAsFactors = FALSE
  )
})
comparison <- do.call(rbind, comparison_rows)

cat("Candidates:", nrow(candidates), "\n")
cat("Branch-labelled pathway rows:", nrow(pathways), "\n")
cat("Unique pathways:", sum(comparison$Shared_Count), "\n")
cat("Exact course-set matches:", sum(comparison$Exact_Match), "/", nrow(comparison), "\n")
if (nrow(pathways) != 438L) {
  message("NOTE: Branch-labelled row count differs from V3 (438).",
          " Branch structure may have changed; unique pathways are validated separately.")
}
if (!all(comparison$Exact_Match) || sum(comparison$Shared_Count) != 428L) {
  print(comparison[!comparison$Exact_Match, ], row.names = FALSE)
  stop("Pathway mismatch with V3; no files written")
}

# Preserve V3 restriction notes by matching the actual course sets, not
# branch IDs. If a single course set has contradictory notes, stop rather
# than inventing the correct eligibility condition.
old_keys <- paste(original_pathways$target_course,
                  vapply(original_pathways$prerequisites, normalize_path, character(1)),
                  sep = "||")
old_notes <- as.character(original_pathways$additional_requirement)
old_notes[is.na(old_notes)] <- ""
key_to_note <- split(old_notes, old_keys)
ambiguous <- names(Filter(function(z) length(unique(z)) > 1L, key_to_note))
if (length(ambiguous)) {
  stop("V3 has multiple eligibility notes for the same course set: ",
       paste(ambiguous, collapse = ", "),
       ". This needs manual branch-level mapping; no files written.")
}
new_keys <- paste(pathways$target_course,
                  vapply(pathways$prerequisites, normalize_path, character(1)),
                  sep = "||")
if (!all(unique(new_keys) %in% names(key_to_note))) {
  stop("Some shared-parser pathways lack an original restriction record")
}
pathways$additional_requirement <- vapply(
  new_keys, function(k) unique(key_to_note[[k]])[[1]], character(1)
)

# Verify restriction notes against the entire original set of course/condition
# pairs (branch numbers can differ even when eligibility is identical).
restriction_pairs <- function(keys, notes) {
  sort(unique(paste(keys, ifelse(is.na(notes), "", notes), sep = "|||")))
}
old_restrictions <- restriction_pairs(old_keys, old_notes)
new_restrictions <- restriction_pairs(new_keys, pathways$additional_requirement)
if (!identical(old_restrictions, new_restrictions)) {
  stop("Eligibility restriction mapping differs from V3; no files written")
}

# Build an audit without modifying the validated V3 audit.
new_audit <- lapply(candidates$course, function(code) {
  p <- pathways[pathways$target_course == code, , drop = FALSE]
  branches <- get_shared_branches(code)
  described <- vapply(seq_along(branches), function(i) {
    clauses <- vapply(branches[[i]], function(cl) {
      paste0("Choose ", cl$k, " of (", paste(cl$sources, collapse = ", "), ")")
    }, character(1))
    paste0("Branch ", i, ": ", paste(clauses, collapse = " AND "))
  }, character(1))
  data.frame(
    Course = code,
    Original_Requirement = candidates$prereq_text[match(code, candidates$course)],
    Corrected_Clauses = paste(described, collapse = " OR "),
    Generated_Count = nrow(p),
    Generated_Pathways = paste(paste0("B", p$branch_id, ": ", p$prerequisites),
                               collapse = " | "),
    Review_Status = "Shared parser - course sets validated against V3",
    Notes = "Eligibility notes transferred from V3 by course set",
    stringsAsFactors = FALSE
  )
})
new_audit <- do.call(rbind, new_audit)
restrictions <- pathways[nzchar(pathways$additional_requirement),
                         c("target_course", "branch_id", "option_id",
                           "prerequisites", "additional_requirement"), drop = FALSE]

# Write NEW files only after all validations passed.
write.csv(candidates, "output/tables/rq4_candidates_shared.csv", row.names = FALSE)
write.csv(pathways, "output/tables/rq4_pathways_shared.csv", row.names = FALSE)
write.csv(new_audit, "output/tables/rq4_full_audit_shared.csv", row.names = FALSE, na = "")
write.csv(restrictions, "output/tables/rq4_pathway_restrictions_shared.csv", row.names = FALSE)
write.csv(comparison, "output/tables/rq4_shared_pathway_comparison.csv", row.names = FALSE)

cat("Restriction mappings validated against V3.\n")
cat("PASS: 98/98 exact matches; 428 unique pathways. Original V3 files preserved.\n")
