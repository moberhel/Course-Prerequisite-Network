# Tests for R/01_requirements.R
# Run from the repository root:  Rscript tests/test_requirements.R
# Uses base R only (no testthat dependency). Exits non-zero if any test fails.

suppressPackageStartupMessages({
  source("R/00_load_network.R")
  source("R/01_requirements.R")
})

failures <- 0

test <- function(name, expr) {
  ok <- tryCatch({
    force(expr)
    TRUE
  }, error = function(e) {
    message("    ", conditionMessage(e))
    FALSE
  })
  cat(sprintf("[%s] %s\n", if (ok) "PASS" else "FAIL", name))
  if (!ok) failures <<- failures + 1
}

expect_equal <- function(actual, expected) {
  if (!isTRUE(all.equal(actual, expected))) {
    stop(sprintf("expected %s, got %s",
                 paste(format(expected), collapse = " "),
                 paste(format(actual), collapse = " ")))
  }
}

expect_error <- function(expr, pattern) {
  msg <- tryCatch({
    force(expr)
    NULL
  }, error = function(e) conditionMessage(e))
  if (is.null(msg)) stop("expected an error, none was raised")
  if (!grepl(pattern, msg)) stop(sprintf("error '%s' did not match '%s'", msg, pattern))
}

expect_warning <- function(expr, pattern) {
  msg <- NULL
  value <- withCallingHandlers(expr, warning = function(w) {
    msg <<- c(msg, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  if (is.null(msg)) stop("expected a warning, none was raised")
  if (!any(grepl(pattern, msg))) {
    stop(sprintf("warning '%s' did not match '%s'", paste(msg, collapse = "; "), pattern))
  }
  invisible(value)
}

# Hand-built course data with the columns the helper reads.
# edges: data.frame(source, target, requirement, n_alternatives, in_every_path);
# type defaults to "prereq".
# text: optional calendar wording, as c(<course> = "<prereq_text>").
toy <- function(courses, edges, retired = character(0), text = NULL) {
  nodes <- data.frame(course = courses, stringsAsFactors = FALSE)
  nodes$in_current_calendar <- !(courses %in% retired)
  if (!is.null(text)) nodes$prereq_text <- unname(text[courses])
  if (is.null(edges$type)) edges$type <- "prereq"
  list(nodes = nodes, edges = edges)
}

edge <- function(source, target, requirement = "required", n_alternatives = 1,
                 in_every_path = TRUE) {
  data.frame(source = source, target = target, requirement = requirement,
             n_alternatives = n_alternatives, in_every_path = in_every_path,
             stringsAsFactors = FALSE)
}

blocked_by <- function(data, removed) {
  req <- build_requirement_clauses(data)
  names(which(removal_impact(req, removed)))
}

# --- Clause construction -----------------------------------------------------

test("clauses: required, one-of group, two-of group, either/or", {
  d <- toy(c("A", "B", "C", "D", "E", "F", "G", "H", "T"), rbind(
    edge("A", "T"),
    edge(c("B", "C"), "T", "one_of", 2),
    edge(c("D", "E", "F"), "T", "two_of", 3),
    edge(c("G", "H"), "T", "one_of", 1, in_every_path = FALSE)
  ))
  cl <- course_clauses(build_requirement_clauses(d), "T")
  expect_equal(length(cl), 4L)
  expect_equal(cl[[1]], list(sources = "A", k = 1L))
  expect_equal(cl[[2]], list(sources = c("B", "C"), k = 1L))
  expect_equal(cl[[3]], list(sources = c("D", "E", "F"), k = 2L))
  expect_equal(cl[[4]], list(sources = c("G", "H"), k = 1L))
})

# T needs one of the two AAA courses AND one of the two BBB courses. Both groups
# have n_alternatives = 2, so only the calendar wording tells them apart.
two_pairs <- function(text) {
  toy(c("AAA 101", "AAA 102", "BBB 101", "BBB 102", "TTT 300"),
      edge(c("AAA 101", "AAA 102", "BBB 101", "BBB 102"), "TTT 300", "one_of", 2),
      text = text)
}

test("equal-size one-of groups are separated by the calendar wording", {
  d <- two_pairs(c("TTT 300" = "One of AAA 101, AAA 102 and one of BBB 102, BBB 101."))
  cl <- course_clauses(build_requirement_clauses(d), "TTT 300")
  expect_equal(cl, list(list(sources = c("AAA 101", "AAA 102"), k = 1L),
                        list(sources = c("BBB 102", "BBB 101"), k = 1L)))
})

test("a bare number in the wording takes the subject before it", {
  d <- two_pairs(c("TTT 300" = "AAA 101 or 102; BBB 101 or 102; third-year standing."))
  cl <- course_clauses(build_requirement_clauses(d), "TTT 300")
  expect_equal(cl, list(list(sources = c("AAA 101", "AAA 102"), k = 1L),
                        list(sources = c("BBB 101", "BBB 102"), k = 1L)))
})

test("equal-size two-of groups are separated too", {
  d <- toy(c("AAA 101", "AAA 102", "BBB 101", "BBB 102", "TTT 300"),
           edge(c("AAA 101", "AAA 102", "BBB 101", "BBB 102"), "TTT 300", "two_of", 2),
           text = c("TTT 300" = "Two of AAA 101, AAA 102 and two of BBB 101, BBB 102."))
  cl <- course_clauses(build_requirement_clauses(d), "TTT 300")
  expect_equal(cl, list(list(sources = c("AAA 101", "AAA 102"), k = 2L),
                        list(sources = c("BBB 101", "BBB 102"), k = 2L)))
})

test("wording that misses a course: warn and keep the groups merged", {
  d <- two_pairs(c("TTT 300" = "One of AAA 101, AAA 102 and one other course."))
  req <- expect_warning(build_requirement_clauses(d), "TTT 300")
  expect_equal(course_clauses(req, "TTT 300"),
               list(list(sources = c("AAA 101", "AAA 102", "BBB 101", "BBB 102"), k = 1L)))
})

test("no calendar wording at all: warn and keep the groups merged", {
  d <- two_pairs(NULL)
  req <- expect_warning(build_requirement_clauses(d), "TTT 300")
  expect_equal(length(course_clauses(req, "TTT 300")), 1L)
})

test("a group split by another course in the wording: warn and keep merged", {
  # The wording lists AAA 101, BBB 101, AAA 102, BBB 102, so cutting it into
  # pairs would give (AAA 101, BBB 101): the required CCC 101 sits inside a pair.
  d <- toy(c("AAA 101", "AAA 102", "BBB 101", "BBB 102", "CCC 101", "TTT 300"),
           rbind(edge(c("AAA 101", "AAA 102", "BBB 101", "BBB 102"), "TTT 300", "one_of", 2),
                 edge("CCC 101", "TTT 300")),
           text = c("TTT 300" = "AAA 101 with CCC 101 or AAA 102, and BBB 101 or BBB 102."))
  req <- expect_warning(build_requirement_clauses(d), "TTT 300")
  expect_equal(length(course_clauses(req, "TTT 300")), 2L)
})

test("courses with no prerequisites have no clauses and start available", {
  d <- toy(c("A", "B"), edge("A", "B"))
  req <- build_requirement_clauses(d)
  expect_equal(course_clauses(req, "A"), list())
  expect_equal(initial_available(req), c(A = TRUE, B = FALSE))
  expect_equal(reachable_courses(req), c(A = TRUE, B = TRUE))
})

test("co-requisite and recommended edges are ignored", {
  e <- edge(c("A", "B"), "C")
  e$type <- c("coreq", "recommended")
  req <- build_requirement_clauses(toy(c("A", "B", "C"), e))
  expect_equal(course_clauses(req, "C"), list())
})

# --- Removal -----------------------------------------------------------------

test("a required edge blocks", {
  d <- toy(c("A", "B"), edge("A", "B"))
  expect_equal(blocked_by(d, "A"), "B")
})

test("one-of with an alternative does not block", {
  d <- toy(c("A", "B", "C"), edge(c("A", "B"), "C", "one_of", 2))
  expect_equal(blocked_by(d, "A"), character(0))
  expect_equal(blocked_by(d, c("A", "B")), "C")
})

test("equal-size one-of groups: losing one whole group blocks", {
  d <- two_pairs(c("TTT 300" = "One of AAA 101, AAA 102 and one of BBB 101, BBB 102."))
  expect_equal(blocked_by(d, "AAA 101"), character(0))
  expect_equal(blocked_by(d, c("AAA 101", "BBB 101")), character(0))
  expect_equal(blocked_by(d, c("AAA 101", "AAA 102")), "TTT 300")
})

test("two-of needs two", {
  d <- toy(c("A", "B", "C", "T"), edge(c("A", "B", "C"), "T", "two_of", 3))
  expect_equal(blocked_by(d, "A"), character(0))
  expect_equal(blocked_by(d, c("A", "B")), "T")
  d2 <- toy(c("A", "B", "T"), edge(c("A", "B"), "T", "two_of", 2))
  expect_equal(blocked_by(d2, "A"), "T")
})

test("either/or branches: losing one branch does not block", {
  # T: either (A and B) or (C); A, B, C are each only in some branches.
  d <- toy(c("A", "B", "C", "T"),
           edge(c("A", "B", "C"), "T", "required", 1, in_every_path = FALSE))
  expect_equal(blocked_by(d, "A"), character(0))
  expect_equal(blocked_by(d, "C"), character(0))
  expect_equal(blocked_by(d, c("A", "B", "C")), "T")
})

test("either/or with a shared required course still blocks on it", {
  # T: X and (either A or B)
  d <- toy(c("X", "A", "B", "T"), rbind(
    edge("X", "T"),
    edge(c("A", "B"), "T", "required", 1, in_every_path = FALSE)
  ))
  expect_equal(blocked_by(d, "X"), "T")
  expect_equal(blocked_by(d, "A"), character(0))
})

test("chain cascade: removing the root blocks everything downstream", {
  # A -> B -> C -> D, all required; E is unrelated.
  d <- toy(c("A", "B", "C", "D", "E"), rbind(
    edge("A", "B"), edge("B", "C"), edge("C", "D")
  ))
  expect_equal(blocked_by(d, "A"), c("B", "C", "D"))
  expect_equal(blocked_by(d, "C"), "D")
})

test("cascade stops at a course that has another route", {
  # A -> B -> D; D accepts one of B or C, and C has no prerequisites.
  d <- toy(c("A", "B", "C", "D", "E"), rbind(
    edge("A", "B"),
    edge(c("B", "C"), "D", "one_of", 2),
    edge("D", "E")
  ))
  expect_equal(blocked_by(d, "A"), "B")
})

test("retired course stays available and cannot be removed", {
  # R is retired and accepted for T; removing A (the other option) does not block.
  d <- toy(c("R", "A", "T", "U"), rbind(
    edge(c("R", "A"), "T", "one_of", 2),
    edge("R", "U")
  ), retired = "R")
  req <- build_requirement_clauses(d)
  expect_equal(req$always_available[["R"]], TRUE)
  expect_equal(blocked_by(d, "A"), character(0))
  expect_equal(reachable_courses(req, removed = "A"), c(R = TRUE, A = FALSE, T = TRUE, U = TRUE))
  expect_error(removal_impact(req, "R"), "cannot be removed")
})

test("unknown course is rejected", {
  req <- build_requirement_clauses(toy(c("A", "B"), edge("A", "B")))
  expect_error(removal_impact(req, "Z"), "Unknown course")
  expect_error(course_clauses(req, "Z"), "Unknown course")
})

test("reachable_courses honours a custom starting set", {
  # B requires A; if A is not available at the start, nothing unlocks.
  d <- toy(c("A", "B", "C"), rbind(edge("A", "B"), edge("B", "C")))
  req <- build_requirement_clauses(d)
  start <- c(A = FALSE, B = FALSE, C = FALSE)
  expect_equal(reachable_courses(req, start), start)
})

# --- Real network ------------------------------------------------------------

d <- load_course_data()
req <- build_requirement_clauses(d)
baseline <- reachable_courses(req)

test("real network: every course is reachable in the baseline", {
  expect_equal(sum(baseline), nrow(d$nodes))
})

test("real network: removal_impact matches a full recomputation", {
  for (course in c("MATH 100", "BIOL 116", "MATH 200", "SOCI 111", "ENGL 112", "COSC 121")) {
    full <- baseline & !reachable_courses(req, removed = course)
    full[course] <- FALSE
    expect_equal(removal_impact(req, course, baseline), full)
  }
})

test("real network: MATH 200 is a required prerequisite of MATH 317", {
  cl <- course_clauses(req, "MATH 317")
  stopifnot(any(vapply(cl, function(c) identical(c$sources, "MATH 200"), logical(1))))
  stopifnot("MATH 317" %in% names(which(removal_impact(req, "MATH 200", baseline))))
})

test("real network: no course falls back to merged equal-size groups", {
  warned <- character(0)
  withCallingHandlers(build_requirement_clauses(d), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_equal(warned, character(0))
})

test("real network: COSC 344 needs one course from each of its three pairs", {
  expect_equal(course_clauses(req, "COSC 344"), list(
    list(sources = c("COSC 210", "COSC 222"), k = 1L),
    list(sources = c("MATH 200", "APSC 248"), k = 1L),
    list(sources = c("MATH 221", "APSC 179"), k = 1L)
  ))
  blocked <- baseline & !reachable_courses(req, removed = c("MATH 221", "APSC 179"))
  stopifnot(blocked[["COSC 344"]])
})

test("real network: CHEM 319 pairs are read from 'CHEM 113 or 123; PHYS 121 or 122'", {
  expect_equal(course_clauses(req, "CHEM 319"), list(
    list(sources = c("CHEM 113", "CHEM 123"), k = 1L),
    list(sources = c("PHYS 121", "PHYS 122"), k = 1L)
  ))
})

cat(sprintf("\n%d failed\n", failures))
if (failures > 0) quit(status = 1)
