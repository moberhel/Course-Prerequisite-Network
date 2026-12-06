# RQ4: export an audit using Brenden's PR #10 parser.
# Run from project-brenden-pr10 (the separate Git worktree).
# Reads our original V3 audit; does not alter either parser or V3.

source("R/00_load_network.R")
source("R/01_requirements.R")

reference_file <- "../project/RQ4/rq4_full_audit_v3.csv"
audit_file <- "../project/RQ4/rq4_brenden_full_audit_v1.csv"
pathways_file <- "../project/RQ4/rq4_brenden_pathways_v1.csv"
comparison_file <- "../project/RQ4/rq4_brenden_vs_v3_detailed.csv"

if (!file.exists(reference_file)) stop("Missing V3 audit: ", reference_file)
if (!exists("course_branches", mode = "function")) {
  stop("course_branches() missing: run from the PR #10 worktree")
}
reference <- read.csv(reference_file, stringsAsFactors = FALSE, check.names = FALSE)
required <- c("Course", "Original_Requirement", "Generated_Pathways")
if (!all(required %in% names(reference))) stop("Unexpected V3 audit columns")
if (anyDuplicated(reference$Course)) stop("Duplicate target-course rows in V3 audit")

req <- build_requirement_clauses(load_course_data())

course_key <- function(x) {
  x <- unique(trimws(as.character(x)))
  x <- sort(x[nzchar(x) & !is.na(x)])
  paste(x, collapse = " + ")
}

clause_text <- function(clause) {
  options <- unique(as.character(clause$sources))
  k <- as.integer(clause$k)
  if (length(k) != 1L || is.na(k) || k < 1L || k > length(options)) {
    stop("Invalid clause: k=", clause$k)
  }
  paste0("Choose ", k, " of (", paste(options, collapse = ", "), ")")
}

clause_choices <- function(clause) {
  options <- sort(unique(as.character(clause$sources)))
  k <- as.integer(clause$k)
  if (length(k) != 1L || is.na(k) || k < 1L || k > length(options)) {
    stop("Invalid clause: k=", clause$k)
  }
  if (k == length(options)) return(list(options))
  combn(options, k, simplify = FALSE)
}

expand_and <- function(clauses, cap = 10000L) {
  paths <- list(character())
  for (clause in clauses) {
    opts <- clause_choices(clause)
    if (length(paths) * length(opts) > cap) stop("Exceeded pathway cap")
    paths <- unlist(lapply(paths, function(path) {
      lapply(opts, function(opt) sort(unique(c(path, opt))))
    }), recursive = FALSE)
    keys <- vapply(paths, course_key, character(1))
    paths <- paths[!duplicated(keys)]
  }
  paths
}

v3_keys <- function(s) {
  if (is.na(s) || !nzchar(trimws(s))) return(character())
  pieces <- strsplit(s, "\\s*\\|\\s*", perl = TRUE)[[1]]
  pieces <- sub("^\\s*B[0-9]+:\\s*", "", pieces)
  sort(unique(vapply(pieces, function(p) {
    course_key(strsplit(p, "\\s*\\+\\s*", perl = TRUE)[[1]])
  }, character(1))))
}

one_course <- function(i) {
  target <- reference$Course[i]
  common <- course_clauses(req, target)
  branches <- course_branches(req, target)
  if (!length(branches)) branches <- list(list())

  descriptions <- character()
  labeled <- character()
  pathway_rows <- list()
  all_keys <- character()

  for (b in seq_along(branches)) {
    clauses <- c(common, branches[[b]])
    descriptions <- c(descriptions, paste0(
      "Branch ", b, ": ",
      if (length(clauses)) paste(vapply(clauses, clause_text, character(1)),
                                 collapse = " AND ") else "No course-based clauses"
    ))
    paths <- expand_and(clauses)
    for (path in paths) {
      key <- course_key(path)
      if (!nzchar(key)) next
      all_keys <- c(all_keys, key)
      labeled <- c(labeled, paste0("B", b, ": ", key))
      pathway_rows[[length(pathway_rows) + 1L]] <- data.frame(
        Course = target,
        Branch = paste0("B", b),
        Prerequisites = key,
        Course_Count = length(path),
        stringsAsFactors = FALSE
      )
    }
  }

  original_keys <- v3_keys(reference$Generated_Pathways[i])
  parser_keys <- sort(unique(all_keys))
  missing <- setdiff(original_keys, parser_keys)
  extra <- setdiff(parser_keys, original_keys)
  matched <- length(missing) == 0L && length(extra) == 0L
  note <- if (matched) {
    "Course sets match V3; eligibility restrictions still require separate verification"
  } else {
    paste0("DIFFERENCE: missing from parser = ", length(missing),
           "; extra in parser = ", length(extra),
           ". Inspect the Calendar wording before adoption")
  }

  audit <- data.frame(
    Course = target,
    Original_Requirement = reference$Original_Requirement[i],
    Corrected_Clauses = paste(descriptions, collapse = " OR "),
    Generated_Count = length(labeled),
    Generated_Pathways = paste(labeled, collapse = " | "),
    Review_Status = if (matched) "Matches V3 course sets - verify restrictions" else
      "Difference from V3 - manual review",
    Notes = note,
    stringsAsFactors = FALSE
  )
  difference <- data.frame(
    Course = target,
    V3_Count_Unique = length(original_keys),
    Brenden_Count_Unique = length(parser_keys),
    Exact_Match = matched,
    Missing_From_Brenden = paste(missing, collapse = " | "),
    Extra_In_Brenden = paste(extra, collapse = " | "),
    V3_Pathways = paste(original_keys, collapse = " | "),
    Brenden_Pathways = paste(parser_keys, collapse = " | "),
    stringsAsFactors = FALSE
  )
  list(audit = audit, comparison = difference, pathways = pathway_rows)
}

results <- lapply(seq_len(nrow(reference)), one_course)
audit <- do.call(rbind, lapply(results, `[[`, "audit"))
comparison <- do.call(rbind, lapply(results, `[[`, "comparison"))
rows <- unlist(lapply(results, `[[`, "pathways"), recursive = FALSE)
pathways <- if (length(rows)) do.call(rbind, rows) else data.frame()
if (nrow(pathways)) {
  pathways$Duplicate_Course_Set <- duplicated(pathways[, c("Course", "Prerequisites")])
}

write.csv(audit, audit_file, row.names = FALSE, na = "")
write.csv(pathways, pathways_file, row.names = FALSE, na = "")
write.csv(comparison, comparison_file, row.names = FALSE, na = "")

cat("Courses audited:", nrow(audit), "\n")
cat("Exact course-set matches:", sum(comparison$Exact_Match), "\n")
cat("Courses requiring review:", sum(!comparison$Exact_Match), "\n")
cat("Branch-labeled pathway rows:", nrow(pathways), "\n")
cat("Repeated course sets across branches:", sum(pathways$Duplicate_Course_Set), "\n")
print(comparison[!comparison$Exact_Match,
                 c("Course", "V3_Count_Unique", "Brenden_Count_Unique")],
      row.names = FALSE)
cat("Full audit:", audit_file, "\n")
cat("Pathway table:", pathways_file, "\n")
cat("Detailed comparison:", comparison_file, "\n")
