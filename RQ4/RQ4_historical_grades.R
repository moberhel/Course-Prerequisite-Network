# RQ4 Retrieve five years of historical prerequisite grades
# Run from the original project folder, not the Brenden worktree.
# Input: RQ4/rq4_full_audit_v3.csv
# Does not modify the audit or the shared prerequisite parser.

for (pkg in c("httr", "jsonlite")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
library(httr)
library(jsonlite)

input_file <- "RQ4/rq4_full_audit_v3.csv"
output_dir <- "output/tables"
cache_dir <- "RQ4/grade_api_cache"
years <- 2021:2025
base_url <- "https://ubcgrades.com/api/v3/course-statistics/distributions/UBCO"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(input_file)) stop("Cannot find ", input_file, ". Set the working directory to the original project root.")

audit <- read.csv(input_file, stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(all(c("Course", "Generated_Pathways") %in% names(audit)))

# Extract unique prerequisite codes from the validated V3 pathway combinations.
pathway_text <- audit$Generated_Pathways
pathway_text <- pathway_text[!is.na(pathway_text) & nzchar(trimws(pathway_text))]
prerequisites <- character()
for (raw in pathway_text) {
  pathways <- strsplit(raw, "\\s*\\|\\s*", perl = TRUE)[[1]]
  for (pathway in pathways) {
    pathway <- sub("^\\s*B[0-9]+:\\s*", "", pathway)
    prerequisites <- c(prerequisites, trimws(strsplit(pathway, "\\s*\\+\\s*", perl = TRUE)[[1]]))
  }
}
prerequisites <- sort(unique(prerequisites[nzchar(prerequisites)]))
invalid <- prerequisites[!grepl("^[A-Z]{2,5} [0-9]{3}[A-Z]?$", prerequisites)]
if (length(invalid)) stop("Unrecognized prerequisite codes: ", paste(invalid, collapse = ", "))
write.csv(data.frame(Course = prerequisites),
          file.path(output_dir, "rq4_unique_prerequisites.csv"), row.names = FALSE)
cat("Target courses:", nrow(audit), "\n")
cat("Unique prerequisites:", length(prerequisites), "\n")

# Cache only successful JSON responses. Failed requests can be retried next run.
get_history <- function(course_code) {
  pieces <- strsplit(course_code, " ", fixed = TRUE)[[1]]
  cached <- file.path(cache_dir, paste0(pieces[1], "_", pieces[2], ".json"))
  if (file.exists(cached)) {
    result <- tryCatch(fromJSON(cached, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(result)) return(list(data = result, status = "cached"))
  }
  url <- paste(base_url, pieces[1], pieces[2], sep = "/")
  for (attempt in 1:3) {
    response <- tryCatch(GET(url, timeout(40), user_agent("COSC421-RQ4-course-analysis")),
                         error = function(e) NULL)
    if (is.null(response)) {
      status <- "connection_error"
    } else {
      code <- status_code(response)
      status <- paste0("http_", code)
      if (code == 200) {
        body <- content(response, "text", encoding = "UTF-8")
        result <- tryCatch(fromJSON(body, simplifyVector = FALSE), error = function(e) NULL)
        if (is.list(result)) {
          writeLines(body, cached, useBytes = TRUE)
          return(list(data = result, status = "http_200"))
        }
        status <- "invalid_json"
      }
      if (!(code %in% c(429, 500, 502, 503, 504))) break
    }
    if (attempt < 3) Sys.sleep(attempt * 2)
  }
  list(data = NULL, status = status)
}

# These are the distinct grade bins used for the median approximation.
# The <50% total must never be added to its detailed sub-bins.
bins <- c("<50%", "50-54%", "55-59%", "60-63%", "64-67%",
          "68-71%", "72-75%", "76-79%", "80-84%", "85-89%", "90-100%")
midpoints <- c(25, 52, 57, 61.5, 65.5, 69.5, 73.5, 77.5, 82, 87, 95)
low_bins <- c("0-9%", "10-19%", "20-29%", "30-39%", "40-49%")

read_bin <- function(grades, name) {
  value <- grades[[name]]
  if (is.null(value) || !length(value)) return(NA_real_)
  number <- suppressWarnings(as.numeric(value[[1]]))
  if (length(number) != 1 || !is.finite(number) || number < 0) return(NA_real_)
  number
}

get_counts <- function(record) {
  grades <- record$grades
  if (is.null(grades) || !is.list(grades)) return(setNames(rep(NA_real_, length(bins)), bins))
  counts <- vapply(bins, function(b) read_bin(grades, b), numeric(1))
  if (is.na(counts["<50%"])) {
    details <- vapply(low_bins, function(b) read_bin(grades, b), numeric(1))
    if (all(!is.na(details))) counts["<50%"] <- sum(details)
  }
  counts
}

# The midpoint of the median grade bin approximates the student-level median.
grouped_median <- function(counts) {
  n <- sum(counts)
  if (!is.finite(n) || n <= 0) return(NA_real_)
  # For even n, use both middle observations.
  positions <- c(floor((n + 1) / 2), ceiling((n + 1) / 2))
  edges <- cumsum(counts)
  indices <- vapply(positions, function(p) which(edges >= p)[1], integer(1))
  mean(midpoints[indices])
}

course_rows <- vector("list", length(prerequisites))
session_rows <- list()
bin_rows <- list()

for (i in seq_along(prerequisites)) {
  course_code <- prerequisites[i]
  cat(sprintf("[%d/%d] %s\n", i, length(prerequisites), course_code))
  answer <- get_history(course_code)
  history <- answer$data
  pooled <- setNames(rep(0, length(bins)), bins)
  available_sessions <- 0L
  included_sessions <- 0L
  excluded_sessions <- 0L
  years_present <- integer()
  years_used <- integer()

  if (!is.null(history)) {
    for (record in history) {
      year <- suppressWarnings(as.integer(record$year))
      session <- as.character(record$session)
      if (length(year) != 1 || is.na(year) || !year %in% years ||
          length(session) != 1 || !session %in% c("W", "S")) next
      available_sessions <- available_sessions + 1L
      years_present <- c(years_present, year)
      counts <- get_counts(record)
      missing <- names(counts)[is.na(counts)]
      complete <- length(missing) == 0 && sum(counts) > 0
      if (complete) {
        included_sessions <- included_sessions + 1L
        years_used <- c(years_used, year)
        pooled <- pooled + counts
      } else {
        excluded_sessions <- excluded_sessions + 1L
      }
      session_rows[[length(session_rows) + 1L]] <- data.frame(
        Course = course_code, Year = year, Session = session,
        Bin_Total = if (complete) sum(counts) else NA_real_,
        Complete = complete, Missing_Bins = paste(missing, collapse = "; "),
        Included_In_Median = complete, stringsAsFactors = FALSE
      )
      bin_rows[[length(bin_rows) + 1L]] <- data.frame(
        Course = course_code, Year = year, Session = session,
        Grade_Bin = bins, Students = as.numeric(counts),
        Session_Complete = complete, stringsAsFactors = FALSE
      )
    }
  }
  total <- sum(pooled)
  median <- if (total > 0) grouped_median(pooled) else NA_real_
  course_rows[[i]] <- data.frame(
    Course = course_code,
    Historical_Median_Est = median,
    Difficulty_Score = if (is.na(median)) NA_real_ else 100 - median,
    Students_Included = total,
    Years_Available = length(unique(years_present)),
    Years_Used = length(unique(years_used)),
    Sessions_Available = available_sessions,
    Sessions_Used = included_sessions,
    Sessions_Excluded = excluded_sessions,
    Data_Status = if (included_sessions > 0) {
      if (excluded_sessions > 0) "partial" else "complete_available_sessions"
    } else if (available_sessions > 0) "no_complete_sessions"
    else if (is.null(history)) answer$status else "no_records_2021_2025",
    stringsAsFactors = FALSE
  )
  if (i %% 10 == 0 || i == length(prerequisites)) {
    write.csv(do.call(rbind, course_rows[seq_len(i)]),
              file.path(output_dir, "rq4_historical_course_grades.csv"), row.names = FALSE, na = "")
  }
  if (answer$status == "http_200") Sys.sleep(0.15)
}

course_summary <- do.call(rbind, course_rows)
write.csv(course_summary, file.path(output_dir, "rq4_historical_course_grades.csv"), row.names = FALSE, na = "")
if (length(session_rows)) {
  write.csv(do.call(rbind, session_rows),
            file.path(output_dir, "rq4_historical_session_quality.csv"), row.names = FALSE, na = "")
}
if (length(bin_rows)) {
  write.csv(do.call(rbind, bin_rows),
            file.path(output_dir, "rq4_historical_grade_bins.csv"), row.names = FALSE, na = "")
}

cat("\nFinished: ", nrow(course_summary), " unique prerequisite courses\n", sep = "")
cat("Courses with estimated medians: ", sum(!is.na(course_summary$Historical_Median_Est)), "\n", sep = "")
cat("Courses without estimated medians: ", sum(is.na(course_summary$Historical_Median_Est)), "\n", sep = "")
cat("\nCourse results: ", file.path(output_dir, "rq4_historical_course_grades.csv"), "\n", sep = "")
cat("Session quality: ", file.path(output_dir, "rq4_historical_session_quality.csv"), "\n", sep = "")
cat("Grade-bin data: ", file.path(output_dir, "rq4_historical_grade_bins.csv"), "\n", sep = "")
cat("These are grouped-bin median estimates, not exact student-level medians.\n")
cat("No pathway rankings or eligibility restrictions are calculated in this script.\n")
