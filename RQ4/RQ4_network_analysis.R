# RQ4: validated prerequisite pathways
# Run from the project root in RStudio

source("R/00_load_network.R")
source("R/01_requirements.R")

course_data <- load_course_data()
courses <- course_data$nodes
edges <- course_data$edges
req <- build_requirement_clauses(course_data)

dir.create("RQ4", showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

science_subjects <- c(
  "ASTR", "BIOC", "BIOL", "CHEM", "COSC", "DATA",
  "EESC", "MATH", "PHYS", "STAT", "SCIE", "FWSC"
)

science_upper <- subset(
  courses,
  subject %in% science_subjects & level >= 300 &
    tolower(as.character(in_current_calendar)) == "true"
)

has_alternatives <- function(code) {
  cl <- course_clauses(req, code)
  any(vapply(cl, function(x) length(x$sources) > x$k, logical(1)))
}

candidates <- science_upper[vapply(
  science_upper$course, has_alternatives, logical(1)
), ]

# Do not overwrite the initial candidate list
write.csv(candidates, "output/tables/rq4_candidates_v3.csv", row.names = FALSE)

# Each clause means select k courses from its options
clause <- function(options, k = 1L) {
  list(sources = options, k = as.integer(k))
}

# A branch contains AND-connected clauses and its own restrictions
branch <- function(..., restriction = "") {
  list(clauses = list(...), restriction = restriction)
}

# Simple cases: select one course from every group
simple_groups <- list(
  "BIOL 308" = list(c("MATH 101", "MATH 103"), c("BIOL 201", "GEOG 207")),
  "BIOL 414" = list(c("BIOL 202", "GEOG 271"), c("BIOL 201", "GEOG 207")),
  "CHEM 301" = list(c("MATH 101", "MATH 103"), c("CHEM 201", "CHEM 210")),
  "CHEM 302" = list(c("MATH 101", "MATH 103"), c("CHEM 113", "CHEM 123"), c("PHYS 121", "PHYS 122")),
  "CHEM 317" = list(c("MATH 101", "MATH 103"), c("CHEM 204", "CHEM 214"), c("PHYS 121", "PHYS 122")),
  "CHEM 319" = list(c("CHEM 113", "CHEM 123"), c("PHYS 121", "PHYS 122")),
  "CHEM 335" = list(c("CHEM 204", "CHEM 214"), c("CHEM 201", "CHEM 210")),
  "COSC 406" = list(c("MATH 200", "APSC 248"), c("MATH 221", "APSC 179")),
  "EESC 425" = list(c("EESC 204", "EESC 323"), c("EESC 203", "EESC 325")),
  "PHYS 305" = list(c("MATH 101", "MATH 103"), c("PHYS 121", "PHYS 122")),
  "PHYS 310" = list(c("MATH 101", "MATH 103"), c("PHYS 121", "PHYS 122")),
  "PHYS 314" = list(c("MATH 101", "MATH 103"), c("PHYS 121", "PHYS 122")),
  "PHYS 320" = list(c("MATH 101", "MATH 103"), c("PHYS 121", "PHYS 122")),
  "PHYS 360" = list(c("MATH 101", "MATH 103"), c("PHYS 121", "PHYS 122")),
  "COSC 344" = list(c("COSC 210", "COSC 222"), c("MATH 200", "APSC 248"), c("MATH 221", "APSC 179"))
)

# These rules are reconstructed from the original prerequisite descriptions
manual_branches <- list(
  "COSC 304" = list(
    branch(clause("COSC 222")),
    branch(clause(c("COSC 111", "COSC 121", "COSC 123")), restriction = "Third-year standing")
  ),
  "COSC 310" = list(
    branch(clause("COSC 210"), clause(c("COSC 222", "COSC 223"))),
    branch(clause(c("COSC 210", "COSC 222", "COSC 223")), restriction = "Third-year standing")
  ),
  "DATA 311" = list(
    branch(clause(c("STAT 205", "STAT 230")), clause(c("COSC 111", "APSC 177"))),
    branch(clause(c("APSC 254", "BIOL 202", "PSYO 373")), clause(c("COSC 111", "APSC 177")),
           restriction = "More than 75% in selected APSC/BIOL/PSYO course; verify scope of shared COSC/APSC clause")
  ),
  "EESC 301" = list(
    branch(clause(c("EESC 222", "EESC 204", "CHEM 211"), 2L), restriction = "Third-year standing"),
    branch(clause("BIOL 116"), clause("BIOL 125"), restriction = "Third-year standing"),
    branch(clause(c("CHEM 113", "CHEM 123")), clause(c("BIOL 116", "BIOL 125")), restriction = "Third-year standing"),
    branch(clause(c("ENGR 341", "ENGR 342")), restriction = "Third-year standing")
  ),
  "EESC 309" = list(
    branch(clause(c("CHEM 113", "CHEM 123")), clause(c("EESC 101", "EESC 111", "EESC 112", "EESC 121"), 2L)),
    branch(clause(c("CHEM 113", "CHEM 123")), clause("GEOG 108"), clause("GEOG 109")),
    branch(clause(c("CHEM 113", "CHEM 123")), clause(c("BIOL 201", "BIOL 203"))),
    branch(clause(c("CHEM 113", "CHEM 123")), clause(c("CHEM 301", "CHEM 302")))
  ),
  "EESC 312" = list(
    branch(clause(c("BIOL 125", "EESC 101", "EESC 111", "EESC 112", "GEOG 108", "GEOG 109"), 2L)),
    branch(clause(c("BIOL 125", "EESC 111", "EESC 112", "GEOG 108", "GEOG 109", "SUST 100"), 2L)),
    branch(clause(c("BIOL 201", "BIOL 210", "GEOG 207")))
  ),
  "EESC 316" = list(
    branch(clause(c("BIOL 125", "EESC 101", "EESC 112", "GEOG 108", "GEOG 109", "SUST 100"), 2L)),
    branch(clause(c("BIOL 201", "BIOL 210", "EESC 212", "EESC 312", "GEOG 200", "GEOG 207")))
  ),
  "EESC 342" = list(
    branch(clause("MATH 100"), clause(c("PHYS 111", "PHYS 112")),
           clause(c("EESC 111", "EESC 121", "GEOG 109", "EESC 205", "GEOG 205")), restriction = "Third-year standing"),
    branch(clause(c("ENGR 340", "ENGR 341")), restriction = "Third-year standing")
  ),
  "EESC 350" = list(
    branch(clause("MATH 100"), clause(c("EESC 111", "EESC 121")), clause(c("PHYS 121", "PHYS 122"))),
    branch(clause("ENGR 340"))
  ),
  "EESC 398" = list(
    branch(clause(c(
      "APSC 176", "APSC 201", "CORH 203", "ENGL 109",
      "ENGL 112", "ENGL 113", "ENGL 150", "ENGL 151",
      "ENGL 153", "ENGL 154", "ENGL 155", "ENGL 156"
    )), restriction = "Three credits required; each listed option assumed to be 3 credits")
  ),
  "EESC 423" = list(
    branch(clause(c("EESC 204", "EESC 309", "EESC 323"))),
    branch(clause("EESC 111"), clause("CHEM 301"))
  ),
  "FWSC 375" = list(
    branch(clause("BIOL 125"), restriction = "Third-year standing in specified programs"),
    branch(clause("BIOL 117"), clause("BIOL 122"),
           restriction = "Third-year standing in specified programs")
  )
)

# All listed EESC 398 options are treated as 3-credit courses (user verified)
excluded_pending <- character(0)

# DATA 311 has two branches; retain a note to confirm scope of the COSC/APSC requirement
needs_calendar_confirmation <- c("DATA 311")

# Convert one group to the same branch format used for complex cases
get_branches <- function(code) {
  if (code %in% excluded_pending) return(NULL)
  if (code %in% names(manual_branches)) return(manual_branches[[code]])
  if (code %in% names(simple_groups)) {
    cls <- lapply(simple_groups[[code]], clause)
    return(list(list(clauses = cls, restriction = "")))
  }
  cls <- course_clauses(req, code)
  list(list(clauses = cls, restriction = ""))
}

# Generate combinations for a branch without discarding standing-specific alternatives
expand_branch <- function(br, max_paths = 1000L) {
  paths <- list(character(0))
  for (cl in br$clauses) {
    options <- combn(unique(cl$sources), as.integer(cl$k), simplify = FALSE)
    if (length(paths) * length(options) > max_paths) return(NULL)
    next_paths <- list()
    for (p in paths) for (o in options) {
      next_paths[[length(next_paths) + 1L]] <- sort(unique(c(p, o)))
    }
    key <- vapply(next_paths, paste, collapse = "|", FUN.VALUE = character(1))
    paths <- next_paths[!duplicated(key)]
  }
  paths
}

# Build pathway rows with branch IDs and eligibility conditions
all_rows <- list()
failures <- character(0)
for (code in candidates$course) {
  bs <- get_branches(code)
  if (is.null(bs)) next
  for (b in seq_along(bs)) {
    paths <- expand_branch(bs[[b]])
    if (is.null(paths)) {
      failures <- c(failures, code)
      next
    }
    for (i in seq_along(paths)) {
      all_rows[[length(all_rows) + 1L]] <- data.frame(
        target_course = code,
        branch_id = b,
        option_id = i,
        prerequisites = paste(paths[[i]], collapse = " + "),
        number_of_courses = length(paths[[i]]),
        additional_requirement = bs[[b]]$restriction,
        stringsAsFactors = FALSE
      )
    }
  }
}
pathways <- do.call(rbind, all_rows)

# These statuses are review states, not automatic proof of correctness
pathways$review_status <- "Needs manual check"
pathways$review_status[pathways$target_course %in% names(simple_groups)] <- "Corrected definition - verify"
pathways$review_status[pathways$target_course %in% names(manual_branches)] <- "Manual branches - verify"
pathways$review_status[pathways$target_course %in% needs_calendar_confirmation] <- "Ambiguous wording - verify"

write.csv(pathways, "output/tables/rq4_pathways_v3.csv", row.names = FALSE)

# Keep the original audit intact; save a new audit file separately
new_audit <- lapply(candidates$course, function(code) {
  p <- pathways[pathways$target_course == code, , drop = FALSE]
  bs <- get_branches(code)
  formatted <- if (is.null(bs)) "Credit-based rule needs verification" else paste(
    vapply(seq_along(bs), function(i) {
      cl <- vapply(bs[[i]]$clauses, function(x) {
        paste0("Choose ", x$k, " of (", paste(x$sources, collapse = ", "), ")")
      }, character(1))
      paste0("Branch ", i, ": ", paste(cl, collapse = " AND "))
    }, character(1)), collapse = " OR "
  )
  status <- if (code %in% excluded_pending) "Excluded - credit check" else if (
    code %in% needs_calendar_confirmation) "Ambiguous wording - verify" else if (
      code %in% names(manual_branches)) "Manual branches - verify" else if (
        code %in% names(simple_groups)) "Corrected definition - verify" else "Needs manual check"
  data.frame(
    Course = code,
    Original_Requirement = candidates$prereq_text[match(code, candidates$course)],
    Corrected_Clauses = formatted,
    Generated_Count = nrow(p),
    Generated_Pathways = paste(paste0("B", p$branch_id, ": ", p$prerequisites), collapse = " | "),
    Review_Status = status,
    Notes = "",
    stringsAsFactors = FALSE
  )
})
new_audit <- do.call(rbind, new_audit)
audit_path <- "RQ4/rq4_full_audit_v3.csv"
if (!file.exists(audit_path)) {
  write.csv(new_audit, audit_path, row.names = FALSE, na = "")
} else {
  write.csv(new_audit, "output/tables/rq4_full_audit_v3_preview.csv", row.names = FALSE, na = "")
  message("Existing edited audit v3 kept unchanged; new preview saved to output/tables")
}

# Keep restrictions linked to the specific pathway branch
restrictions <- pathways[nzchar(pathways$additional_requirement),
                         c("target_course", "branch_id", "option_id", "prerequisites", "additional_requirement")]
write.csv(restrictions, "output/tables/rq4_pathway_restrictions_v3.csv", row.names = FALSE)

# Check known course-only combinations
expected_counts <- c(
  "BIOC 304" = 2, "BIOC 308" = 2, "ASTR 401" = 2,
  "COSC 329" = 4, "COSC 344" = 8,
  "COSC 304" = 4, "COSC 310" = 5,
  "EESC 301" = 10, "EESC 309" = 22, "EESC 312" = 33,
  "EESC 316" = 21, "EESC 342" = 12, "EESC 350" = 5,
  "EESC 398" = 12, "EESC 423" = 4, "FWSC 375" = 2
)
actual_counts <- table(pathways$target_course)
check <- data.frame(
  Course = names(expected_counts),
  Expected = as.integer(expected_counts),
  Generated = as.integer(actual_counts[names(expected_counts)])
)
check$Count_Matches <- check$Expected == check$Generated
print(check, row.names = FALSE)
if (!all(check$Count_Matches, na.rm = TRUE) || anyNA(check$Count_Matches)) {
  warning("Some expected pathway counts differ; review the printed table")
}

cat("\nCandidates:", nrow(candidates), "\n")
cat("Generated rows:", nrow(pathways), "\n")
cat("Targets with pathways:", length(unique(pathways$target_course)), "\n")
cat("Excluded pending credit check:", if (length(excluded_pending)) paste(excluded_pending, collapse = ", ") else "None", "\n")
cat("Generation failures:", length(unique(failures)), "\n")
cat("Original audit untouched; check RQ4/rq4_full_audit_v3.csv\n")