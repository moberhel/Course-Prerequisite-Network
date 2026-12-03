# COSC 421 - Shared prerequisite requirement logic (AND / OR clauses)
#
# A plain graph treats every edge as mandatory. Many UBCO prerequisites are
# "one of A, B, C", so removing one of them does not block the course. These
# functions rebuild each course's requirement as a set of clauses that must ALL
# hold (AND), where each clause needs at least k of its source courses (OR):
#   - required edge (in every path)      -> need that course        (k = 1, 1 source)
#   - one_of group (same n_alternatives) -> need >= 1 of the group  (k = 1)
#   - two_of group                       -> need >= 2 of the group  (k = 2)
#   - edges that belong to only some whole-requirement alternatives
#     ("either (a) ... or (b) ...")      -> need >= 1 of them       (k = 1)
#
# Caveats:
#   * Standing, permission, credit-count and program restrictions are NOT
#     modelled (they cannot be expressed as edges), so blocking is a lower bound.
#   * The edge table does not say which one-of options belong together; groups
#     are inferred from n_alternatives, so two groups of equal size on one course
#     are merged (slightly understates blocking).
#   * The edge table does not say which "either (a) or (b)" branch an edge is in,
#     so all branch-only edges of a course form one "at least one of" clause.
#   * Retired codes (not in the current calendar) are treated as always
#     available; they have no recorded requirements of their own.
#
# Usage (run from the repository root):
#   source("R/00_load_network.R")
#   source("R/01_requirements.R")
#   req <- build_requirement_clauses(load_course_data())
#   course_clauses(req, "MATH 200")            # requirement of one course
#   baseline <- reachable_courses(req)         # which courses can be taken at all
#   blocked <- removal_impact(req, "MATH 100", baseline)
#   names(which(blocked))                      # courses lost if MATH 100 is removed

# Build the clause representation from load_course_data() output.
#
# Only prerequisite edges are used (co-requisites and "recommended" links are
# not access barriers).
#
# Returns a list of class "requirement_clauses" with:
#   courses:          every course code, in course_data$nodes order
#   clauses:          named list (one entry per course) of clause lists; each
#                     clause is list(sources = <course codes>, k = <integer>).
#                     Courses with no prerequisites have an empty list.
#   always_available: named logical, TRUE for retired codes
# plus integer-index copies used internally for speed (clause_idx, dependents).
build_requirement_clauses <- function(course_data) {
  nodes <- course_data$nodes
  ids <- nodes$course
  n <- length(ids)
  idx <- setNames(seq_len(n), ids)

  pre <- course_data$edges
  pre <- pre[pre$type == "prereq" & !is.na(pre$source) & !is.na(pre$target), ]
  pre <- pre[!duplicated(pre[, c("source", "target")]), ]

  missing <- setdiff(c(pre$source, pre$target), ids)
  if (length(missing) > 0) {
    stop(sprintf("Edges reference unknown courses: %s",
                 paste(head(missing, 10), collapse = ", ")))
  }

  clause_idx <- rep(list(list()), n)
  names(clause_idx) <- ids

  for (t in unique(pre$target)) {
    e <- pre[pre$target == t, ]
    core <- e[e$in_every_path %in% TRUE, ]
    alt <- e[!(e$in_every_path %in% TRUE), ]
    cl <- list()
    req <- core[core$requirement == "required", ]
    for (s in req$source) cl[[length(cl) + 1]] <- list(src = idx[[s]], k = 1L)
    for (rq in c("one_of", "two_of")) {
      sub <- core[core$requirement == rq, ]
      if (nrow(sub) == 0) next
      for (grp in split(sub, sub$n_alternatives)) {
        src <- unname(idx[grp$source])
        k <- if (rq == "two_of") 2L else 1L
        cl[[length(cl) + 1]] <- list(src = src, k = min(k, length(src)))
      }
    }
    if (nrow(alt) > 0)
      cl[[length(cl) + 1]] <- list(src = unname(idx[alt$source]), k = 1L)
    clause_idx[[t]] <- cl
  }

  clauses <- lapply(clause_idx, function(cl) {
    lapply(cl, function(c) list(sources = ids[c$src], k = c$k))
  })

  # dependents[[i]]: courses whose clauses mention course i (direct successors)
  dependents <- split(unname(idx[pre$target]), factor(pre$source, levels = ids))
  dependents <- lapply(dependents, unique)

  structure(list(
    courses = ids,
    clauses = clauses,
    always_available = setNames(!nodes$in_current_calendar, ids),
    clause_idx = clause_idx,
    dependents = dependents
  ), class = "requirement_clauses")
}

# Clauses for one course: list of list(sources = <course codes>, k = <integer>).
# The course is satisfied when every clause has at least k sources completed.
# An empty list means the course has no prerequisites.
course_clauses <- function(req, course) {
  if (!course %in% req$courses) stop(sprintf("Unknown course: %s", course))
  req$clauses[[course]]
}

# Courses available before any propagation: those with no prerequisite clauses,
# plus retired codes.
initial_available <- function(req) {
  lengths(req$clause_idx) == 0 | req$always_available
}

# Courses that can eventually be taken (fixpoint over the clauses).
#
# available_start: named logical over req$courses; defaults to
#                  initial_available(req).
# removed:         course codes that are unavailable and can never be unlocked.
#                  Retired codes cannot be removed (they are always available).
# Returns a named logical vector over req$courses.
reachable_courses <- function(req, available_start = initial_available(req),
                              removed = character(0)) {
  removed_i <- removed_index(req, removed)
  avail <- available_start
  avail[removed_i] <- FALSE
  todo <- which(lengths(req$clause_idx) > 0 & !req$always_available)
  todo <- setdiff(todo, removed_i)
  propagate_clauses(req, avail, todo)
}

# Courses that are reachable in `baseline` but not once `removed` are taken out.
#
# removed:  one or more course codes (not retired).
# baseline: reachable_courses(req); pass it in when calling this in a loop.
# Only the removed courses' descendants are recomputed; the result is the same
# as comparing reachable_courses(req, removed = removed) with the baseline.
# Returns a named logical vector over req$courses (the removed courses
# themselves are FALSE).
removal_impact <- function(req, removed, baseline = reachable_courses(req)) {
  removed_i <- removed_index(req, removed)
  desc <- setdiff(requirement_descendants(req, removed_i), removed_i)
  has_clauses <- lengths(req$clause_idx) > 0

  start <- baseline
  start[c(removed_i, desc)] <- FALSE        # reset everything that could be affected
  start[desc[!has_clauses[desc]]] <- TRUE   # descendants without clauses stay available
  start[req$always_available] <- TRUE
  todo <- desc[has_clauses[desc] & !req$always_available[desc]]
  after <- propagate_clauses(req, start, todo)

  blocked <- baseline & !after
  blocked[removed_i] <- FALSE
  blocked
}

# --- Internal helpers --------------------------------------------------------

removed_index <- function(req, removed) {
  unknown <- setdiff(removed, req$courses)
  if (length(unknown) > 0) {
    stop(sprintf("Unknown course(s): %s", paste(unknown, collapse = ", ")))
  }
  i <- match(removed, req$courses)
  if (any(req$always_available[i])) {
    stop(sprintf("Retired course(s) are always available and cannot be removed: %s",
                 paste(removed[req$always_available[i]], collapse = ", ")))
  }
  i
}

# Integer indices of every course downstream of `from_i` along prerequisite
# edges (from_i itself is included only if another start course leads to it).
requirement_descendants <- function(req, from_i) {
  seen <- logical(length(req$courses))
  frontier <- from_i
  while (length(frontier) > 0) {
    nxt <- unique(unlist(req$dependents[frontier], use.names = FALSE))
    nxt <- nxt[!seen[nxt]]
    seen[nxt] <- TRUE
    frontier <- nxt
  }
  which(seen)
}

clause_satisfied <- function(req, t_i, avail) {
  for (cl in req$clause_idx[[t_i]]) if (sum(avail[cl$src]) < cl$k) return(FALSE)
  TRUE
}

# Repeat until nothing changes: a course in `todo` becomes available once all
# its clauses are satisfied by the currently available courses.
propagate_clauses <- function(req, avail, todo) {
  repeat {
    changed <- FALSE
    for (t_i in todo) {
      if (!avail[t_i] && clause_satisfied(req, t_i, avail)) {
        avail[t_i] <- TRUE
        changed <- TRUE
      }
    }
    if (!changed) break
  }
  avail
}
