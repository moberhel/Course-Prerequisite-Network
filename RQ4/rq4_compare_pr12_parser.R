# RQ4: compare the manually reviewed V3 audit with merged PR #12.
# Run from the root of the separate project-pr12-review worktree.
# Does not modify any original RQ4 files or the shared parser.

source("R/00_load_network.R")
source("R/01_requirements.R")

original_audit <- "../project/RQ4/rq4_full_audit_v3.csv"
output_file <- "../project/RQ4/rq4_pr12_parser_comparison.csv"
if (!file.exists(original_audit)) stop("Original audit not found at: ", original_audit)
if (!exists("course_branches", mode = "function")) stop("PR #12 parser is not loaded")

reference <- read.csv(original_audit, stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(all(c("Course", "Generated_Pathways", "Original_Requirement") %in% names(reference)))
req <- build_requirement_clauses(load_course_data())

normalize_path <- function(x) {
  z <- trimws(strsplit(x, "\\s*\\+\\s*", perl = TRUE)[[1]])
  z <- sort(unique(z[nzchar(z)]))
  paste(z, collapse = " + ")
}

reference_paths <- function(value) {
  if (is.na(value) || !nzchar(value)) return(character())
  pieces <- strsplit(value, "\\s*\\|\\s*", perl = TRUE)[[1]]
  pieces <- sub("^\\s*B[0-9]+:\\s*", "", pieces)
  sort(unique(vapply(pieces, normalize_path, character(1))))
}

clause_choices <- function(clause) {
  options <- sort(unique(as.character(clause$sources)))
  k <- as.integer(clause$k)
  if (!length(options) || is.na(k) || k < 1 || k > length(options)) {
    stop("Invalid clause with k = ", clause$k)
  }
  if (k == length(options)) return(list(options))
  combn(options, k, simplify = FALSE)
}

# Expand AND of prerequisite clauses into valid immediate course sets.
expand_clauses <- function(clauses, cap = 10000L) {
  result <- list(character())
  if (!length(clauses)) return(result)
  for (clause in clauses) {
    opts <- clause_choices(clause)
    if (length(result) * length(opts) > cap) stop("Exceeded expansion cap")
    result <- unlist(lapply(result, function(existing) {
      lapply(opts, function(chosen) sort(unique(c(existing, chosen))))
    }), recursive = FALSE)
    keys <- vapply(result, function(z) paste(z, collapse = " + "), character(1))
    result <- result[!duplicated(keys)]
  }
  result
}

brenden_paths <- function(course_code) {
  common <- course_clauses(req, course_code)
  branches <- course_branches(req, course_code)
  if (!length(branches)) branches <- list(list())
  all <- unlist(lapply(branches, function(branch) {
    expand_clauses(c(common, branch))
  }), recursive = FALSE)
  if (!length(all)) return(character())
  sort(unique(vapply(all, function(z) paste(sort(unique(z)), collapse = " + "), character(1))))
}

rows <- lapply(seq_len(nrow(reference)), function(i) {
  target <- reference$Course[i]
  manual <- reference_paths(reference$Generated_Pathways[i])
  err <- NA_character_
  parser <- tryCatch(brenden_paths(target), error = function(e) {
    err <<- conditionMessage(e)
    character()
  })
  only_manual <- setdiff(manual, parser)
  only_parser <- setdiff(parser, manual)
  data.frame(
    Course = target,
    Original_Requirement = reference$Original_Requirement[i],
    Manual_Count_Unique = length(manual),
    Brenden_Count_Unique = length(parser),
    Exact_Match = is.na(err) && !length(only_manual) && !length(only_parser),
    Missing_From_Brenden_Count = length(only_manual),
    Extra_In_Brenden_Count = length(only_parser),
    Missing_From_Brenden = paste(only_manual, collapse = " | "),
    Extra_In_Brenden = paste(only_parser, collapse = " | "),
    Error = ifelse(is.na(err), "", err),
    stringsAsFactors = FALSE
  )
})
comparison <- do.call(rbind, rows)
write.csv(comparison, output_file, row.names = FALSE, na = "")
cat("Compared courses:", nrow(comparison), "\n")
cat("Exact pathway matches:", sum(comparison$Exact_Match), "\n")
cat("Differences or errors:", sum(!comparison$Exact_Match), "\n")
print(comparison[!comparison$Exact_Match,
                 c("Course", "Manual_Count_Unique", "Brenden_Count_Unique",
                   "Missing_From_Brenden_Count", "Extra_In_Brenden_Count", "Error")],
      row.names = FALSE)
cat("Comparison saved:", output_file, "\n")
