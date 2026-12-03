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

# Hand-built course data with the columns the helper reads.
# edges: data.frame(source, target, requirement, n_alternatives, in_every_path);
# type defaults to "prereq".
toy <- function(courses, edges, retired = character(0)) {
  nodes <- data.frame(course = courses, stringsAsFactors = FALSE)
  nodes$in_current_calendar <- !(courses %in% retired)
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

cat(sprintf("\n%d failed\n", failures))
if (failures > 0) quit(status = 1)
