# RQ4: Test historical UBCO grade data and estimate five-year medians

# Install packages if needed
for (pkg in c("httr", "jsonlite")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

library(httr)
library(jsonlite)

base_url <- "https://ubcgrades.com/api/v3"
years_to_use <- 2021:2025

# Request JSON data from the UBC Grades API
get_api_data <- function(endpoint) {
  url <- paste0(base_url, "/", endpoint)
  response <- tryCatch(
    GET(url, timeout(30)),
    error = function(e) {
      message("Request failed: ", conditionMessage(e))
      NULL
    }
  )

  if (is.null(response)) return(NULL)

  cat("\nURL:", url, "\n")
  cat("HTTP status:", status_code(response), "\n")

  if (status_code(response) != 200) {
    cat(substr(content(response, "text", encoding = "UTF-8"), 1, 300), "\n")
    return(NULL)
  }

  tryCatch(
    fromJSON(content(response, "text", encoding = "UTF-8"),
             simplifyVector = FALSE),
    error = function(e) {
      message("JSON parsing failed: ", conditionMessage(e))
      NULL
    }
  )
}

# The yearsessions/UBCO endpoint returned 404, so we do not call it.
# Historical course records already include their year and session.

# Confirm known single-session data for CHEM 204 and CHEM 214
chem204_2024w <- get_api_data("grades/UBCO/2024W/CHEM/204")
chem214_2024w <- get_api_data("grades/UBCO/2024W/CHEM/214")

print_session_summary <- function(records, course_name) {
  if (is.null(records) || !length(records)) {
    cat("\nNo 2024W records for", course_name, "\n")
    return(invisible(NULL))
  }
  sections <- Filter(function(x) !is.null(x$section) &&
                       x$section != "OVERALL", records)
  if (!length(sections)) {
    cat("\nNo individual section records for", course_name, "\n")
    return(invisible(NULL))
  }
  cat("\n", course_name, "- 2024W sections:\n", sep = "")
  print(data.frame(
    Section = vapply(sections, function(x) as.character(x$section), character(1)),
    Mean = vapply(sections, function(x) if (is.null(x$average)) NA_real_ else as.numeric(x$average), numeric(1)),
    Median = vapply(sections, function(x) if (is.null(x$median)) NA_real_ else as.numeric(x$median), numeric(1)),
    Reported = vapply(sections, function(x) if (is.null(x$reported)) NA_real_ else as.numeric(x$reported), numeric(1))
  ), row.names = FALSE)
}

print_session_summary(chem204_2024w, "CHEM 204")
print_session_summary(chem214_2024w, "CHEM 214")

# Retrieve historical grade distributions for both courses
chem204_history <- get_api_data("course-statistics/distributions/UBCO/CHEM/204")
chem214_history <- get_api_data("course-statistics/distributions/UBCO/CHEM/214")

# Each grade bin represents an interval, not an exact grade
# The below-50 aggregate is used instead of its five sub-bins when present
grade_bins <- c(
  "<50%", "50-54%", "55-59%", "60-63%", "64-67%",
  "68-71%", "72-75%", "76-79%", "80-84%", "85-89%", "90-100%"
)
grade_midpoints <- c(25, 52, 57, 61.5, 65.5, 69.5, 73.5, 77.5, 82, 87, 95)
low_bins <- c("0-9%", "10-19%", "20-29%", "30-39%", "40-49%")

# Return NA for absent bins rather than assuming zero
get_grade_counts <- function(record) {
  grades <- record$grades
  if (is.null(grades)) return(setNames(rep(NA_real_, length(grade_bins)), grade_bins))

  read_count <- function(bin) {
    value <- grades[[bin]]
    if (is.null(value) || length(value) != 1) return(NA_real_)
    answer <- suppressWarnings(as.numeric(value))
    if (!is.finite(answer) || answer < 0) return(NA_real_)
    answer
  }

  below_50 <- read_count("<50%")
  if (is.na(below_50)) {
    detail <- vapply(low_bins, read_count, numeric(1))
    if (all(!is.na(detail))) below_50 <- sum(detail)
  }

  counts <- c("<50%" = below_50,
              vapply(grade_bins[-1], read_count, numeric(1)))
  names(counts) <- grade_bins
  counts
}

# Approximate median based on the grade-bin midpoints and student frequencies
weighted_bin_median <- function(counts) {
  if (anyNA(counts) || sum(counts) <= 0) return(NA_real_)
  expanded_cumulative <- cumsum(counts)
  total <- sum(counts)
  left <- which(expanded_cumulative >= floor((total + 1) / 2))[1]
  right <- which(expanded_cumulative >= ceiling((total + 1) / 2))[1]
  mean(grade_midpoints[c(left, right)])
}

analyze_course <- function(history, course_name, reference_2024w = NULL) {
  cat("\n==========", course_name, "(2021-2025) ==========\n")

  if (is.null(history) || !length(history)) {
    cat("No historical data returned.\n")
    return(invisible(NULL))
  }

  five_years <- Filter(function(x) {
    year <- suppressWarnings(as.integer(x$year))
    length(year) == 1 && !is.na(year) && year %in% years_to_use
  }, history)

  if (!length(five_years)) {
    cat("No historical records in the selected five years.\n")
    return(invisible(NULL))
  }

  counts_list <- lapply(five_years, get_grade_counts)
  complete <- vapply(counts_list, function(x) all(!is.na(x)), logical(1))
  observed_students <- vapply(counts_list, function(x) sum(x, na.rm = TRUE), numeric(1))

  session_check <- data.frame(
    Year = vapply(five_years, function(x) as.character(x$year), character(1)),
    Session = vapply(five_years, function(x) as.character(x$session), character(1)),
    Recorded_Bin_Counts = observed_students,
    Complete_Distribution = complete,
    Missing_Bins = vapply(counts_list, function(x) paste(names(x)[is.na(x)], collapse = "; "), character(1)),
    stringsAsFactors = FALSE
  )

  cat("\nSession data-quality check:\n")
  print(session_check, row.names = FALSE)
  cat("\nComplete sessions:", sum(complete), "of", length(complete), "\n")

  # Validate the 2024W bin total against the independently reported section count
  if (!is.null(reference_2024w)) {
    section_records <- Filter(function(x) !is.null(x$section) && x$section != "OVERALL", reference_2024w)
    reported <- sum(vapply(section_records, function(x) if (is.null(x$reported)) NA_real_ else as.numeric(x$reported), numeric(1)))
    rows_2024w <- session_check$Year == "2024" & session_check$Session == "W"
    if (sum(rows_2024w) == 1 && is.finite(reported)) {
      observed <- session_check$Recorded_Bin_Counts[rows_2024w]
      cat("2024W API reported:", reported,
          "| Historical bin counts:", observed,
          "| Match:", session_check$Complete_Distribution[rows_2024w] && observed == reported, "\n")
    }
  }

  if (!any(complete)) {
    cat("No complete sessions: cannot calculate a reliable pooled estimate.\n")
    return(invisible(list(sessions = session_check, grade_table = NULL,
                          estimated_median = NA_real_)))
  }

  # Exclude incomplete sessions instead of silently treating unknown counts as zero
  pooled_counts <- Reduce("+", counts_list[complete])
  grade_table <- data.frame(
    Grade_Range = grade_bins,
    Students = as.numeric(pooled_counts),
    Assumed_Midpoint = grade_midpoints
  )

  cat("\nCombined grade counts from complete sessions:\n")
  print(grade_table, row.names = FALSE)

  median_estimate <- weighted_bin_median(pooled_counts)
  difficulty <- 100 - median_estimate

  cat("\n", course_name, " five-year results:\n", sep = "")
  cat("Complete sessions included:", sum(complete), "\n")
  cat("Students included:", sum(pooled_counts), "\n")
  cat("Estimated median:", median_estimate, "%\n")
  cat("Difficulty (100 - median):", difficulty, "\n")
  cat("Note: This is a grouped-bin approximation, not an exact student-level median.\n")

  invisible(list(
    sessions = session_check,
    grade_table = grade_table,
    estimated_median = median_estimate,
    difficulty = difficulty,
    students = sum(pooled_counts),
    sessions_used = sum(complete)
  ))
}

chem204_result <- analyze_course(chem204_history, "CHEM 204", chem204_2024w)
chem214_result <- analyze_course(chem214_history, "CHEM 214", chem214_2024w)

# Compare the two prerequisite choices only when both have usable data
if (!is.null(chem204_result) && !is.null(chem214_result) &&
    is.finite(chem204_result$difficulty) &&
    is.finite(chem214_result$difficulty)) {
  comparison <- data.frame(
    Course = c("CHEM 204", "CHEM 214"),
    Estimated_Median = c(chem204_result$estimated_median, chem214_result$estimated_median),
    Difficulty = c(chem204_result$difficulty, chem214_result$difficulty),
    Students = c(chem204_result$students, chem214_result$students),
    Sessions_Used = c(chem204_result$sessions_used, chem214_result$sessions_used)
  )
  cat("\nCHEM 204 vs CHEM 214 (five-year comparison):\n")
  print(comparison, row.names = FALSE)
  cat("Lower estimated difficulty:", comparison$Course[which.min(comparison$Difficulty)], "\n")
}
