# COSC 421 - Shared prerequisite requirement logic (AND / OR clauses)
#
# A plain graph treats every edge as mandatory. Many UBCO prerequisites are
# "one of A, B, C", so removing one of them does not block the course. These
# functions rebuild each course's requirement as clauses, where each clause
# needs at least k of its source courses:
#   - required edge                      -> need that course        (k = 1, 1 source)
#   - one_of group                       -> need >= 1 of the group  (k = 1)
#   - two_of group                       -> need >= 2 of the group  (k = 2)
# A course is satisfied when
#   - every clause that applies on every route holds (course_clauses()), AND
#   - if the requirement is "either (a) ... or (b) ...", every clause of at
#     least one branch holds (course_branches()).
#
# Caveats:
#   * Standing, permission, credit-count and program restrictions are NOT
#     modelled (they cannot be expressed as edges).
#   * The edge table does not say which one-of options belong together. Options
#     with different n_alternatives are different groups. When a course has
#     several groups of the same size ("one of A, B and one of C, D": four edges
#     with n_alternatives = 2), they are separated by the order the calendar
#     wording (nodes$prereq_text) cites the courses in. If the wording cannot be
#     used, the groups stay merged and a warning names the course; no course in
#     the current data needs that fallback.
#   * The edge table does not say which "either (a) or (b)" branch an edge is in
#     (in_every_path only says it is not in all of them). Branches are read from
#     the wording: lettered "(a) ... (b) ..." alternatives, or "; or" / ". or" /
#     ", or" between them. If the wording cannot be used, the course needs at
#     least one of its branch courses and a warning names it; no course in the
#     current data needs that fallback.
#   * A branch that names no course ("6 credits of HIST; or HIST 116", "or
#     permission of the instructor", a high-school course) is not counted as a
#     route. If only one branch names courses, those courses are simply
#     required. For these courses blocking is overstated, not a lower bound.
#   * An edge has one role per course, so the edge table cannot express a
#     prerequisite that is required in one branch and an option in another
#     (COSC 310, EESC 301). Those requirements are written out by hand in
#     Data/ubco_requirement_overrides.csv and used in place of the edges.
#   * Retired codes (not in the current calendar) are treated as always
#     available; they have no recorded requirements of their own.
#
# Usage (run from the repository root):
#   source("R/00_load_network.R")
#   source("R/01_requirements.R")
#   req <- build_requirement_clauses(load_course_data())
#   course_clauses(req, "MATH 200")            # clauses needed on every route
#   course_branches(req, "BIOL 204")           # either/or branches, if any
#   baseline <- reachable_courses(req)         # which courses can be taken at all
#   blocked <- removal_impact(req, "MATH 100", baseline)
#   names(which(blocked))                      # courses lost if MATH 100 is removed

# Build the clause representation from load_course_data() output.
#
# Only prerequisite edges are used (co-requisites and "recommended" links are
# not access barriers). nodes$prereq_text is used to separate equal-size option
# groups and either/or branches, and course_data$requirement_overrides replaces
# the requirement of the courses it lists (see the caveats above).
#
# Returns a list of class "requirement_clauses" with:
#   courses:          every course code, in course_data$nodes order
#   clauses:          named list (one entry per course) of the clauses needed on
#                     every route; each clause is
#                     list(sources = <course codes>, k = <integer>).
#   branches:         named list (one entry per course) of either/or branches;
#                     each branch is a list of clauses. Empty for most courses.
#   always_available: named logical, TRUE for retired codes
#   has_requirement:  logical, TRUE for courses with any clause or branch
# plus integer-index copies used internally for speed (clause_idx, branch_idx,
# dependents).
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

  prereq_text <- if (is.null(nodes$prereq_text)) rep(NA_character_, n) else nodes$prereq_text
  names(prereq_text) <- ids

  clauses <- rep(list(list()), n)
  names(clauses) <- ids
  branches <- clauses
  unsplit <- character(0)      # equal-size option groups could not be separated
  unbranched <- character(0)   # either/or branches could not be separated

  overrides <- checked_overrides(course_data$requirement_overrides, ids, pre)

  for (t in unique(pre$target)) {
    if (t %in% overrides$course) {
      written <- override_requirement(overrides[overrides$course == t, ])
      clauses[[t]] <- written$clauses
      branches[[t]] <- written$branches
      next
    }
    parsed <- course_requirement(pre[pre$target == t, ], prereq_text[[t]])
    clauses[[t]] <- parsed$clauses
    branches[[t]] <- parsed$branches
    if (parsed$unsplit) unsplit <- c(unsplit, t)
    if (parsed$unbranched) unbranched <- c(unbranched, t)
  }

  if (length(unsplit) > 0) {
    warning(sprintf(
      paste("Could not separate equal-size option groups from prereq_text for %d",
            "course(s); each is kept as one merged group (understates blocking): %s"),
      length(unsplit), paste(unsplit, collapse = ", ")
    ), call. = FALSE)
  }
  if (length(unbranched) > 0) {
    warning(sprintf(
      paste("Could not separate either/or branches from prereq_text for %d",
            "course(s); each needs at least one of its branch courses instead: %s"),
      length(unbranched), paste(unbranched, collapse = ", ")
    ), call. = FALSE)
  }

  as_index <- function(cl) lapply(cl, function(c) list(src = unname(idx[c$sources]), k = c$k))
  clause_idx <- lapply(clauses, as_index)
  branch_idx <- lapply(branches, function(b) lapply(b, as_index))

  # dependents[[i]]: courses whose requirement mentions course i (direct successors)
  dependents <- split(unname(idx[pre$target]), factor(pre$source, levels = ids))
  dependents <- lapply(dependents, unique)

  structure(list(
    courses = ids,
    clauses = clauses,
    branches = branches,
    always_available = setNames(!nodes$in_current_calendar, ids),
    has_requirement = lengths(clauses) > 0 | lengths(branches) > 0,
    clause_idx = clause_idx,
    branch_idx = branch_idx,
    dependents = dependents
  ), class = "requirement_clauses")
}

# Clauses one course needs on every route: list of
# list(sources = <course codes>, k = <integer>); each needs at least k of its
# sources completed. A course with an "either (a) or (b)" requirement also needs
# one of its course_branches(). A course with neither has no prerequisites.
course_clauses <- function(req, course) {
  if (!course %in% req$courses) stop(sprintf("Unknown course: %s", course))
  req$clauses[[course]]
}

# Either/or branches of one course: a list of branches, each a list of clauses
# (same shape as course_clauses()). At least one branch must have every one of
# its clauses satisfied, on top of the clauses from course_clauses(). An empty
# list means the course has no either/or choice.
course_branches <- function(req, course) {
  if (!course %in% req$courses) stop(sprintf("Unknown course: %s", course))
  req$branches[[course]]
}

# Courses available before any propagation: those with no prerequisites, plus
# retired codes.
initial_available <- function(req) {
  !req$has_requirement | req$always_available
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
  todo <- which(req$has_requirement & !req$always_available)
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
  has_clauses <- req$has_requirement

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

# Validate the hand-written override table (course_data$requirement_overrides;
# NULL or no rows means none). An override replaces the whole requirement of its
# course, so it must name exactly the courses of that course's prerequisite
# edges: the graph and the removal search still follow the edges.
checked_overrides <- function(overrides, ids, pre) {
  if (is.null(overrides) || nrow(overrides) == 0) return(data.frame(course = character(0)))
  unknown <- setdiff(c(overrides$course, overrides$source), ids)
  if (length(unknown) > 0) {
    stop(sprintf("Requirement overrides name unknown course(s): %s",
                 paste(unknown, collapse = ", ")))
  }
  for (t in unique(overrides$course)) {
    rows <- overrides[overrides$course == t, ]
    edge_sources <- pre$source[pre$target == t]
    not_written <- setdiff(edge_sources, rows$source)
    no_edge <- setdiff(rows$source, edge_sources)
    if (length(not_written) > 0 || length(no_edge) > 0) {
      stop(sprintf(
        "Requirement override for %s must name exactly its prerequisite edges (missing: %s; no such edge: %s)",
        t, paste(c(not_written, "-")[seq_len(max(1, length(not_written)))], collapse = ", "),
        paste(c(no_edge, "-")[seq_len(max(1, length(no_edge)))], collapse = ", ")))
    }
    in_group <- paste(ifelse(is.na(rows$branch), "", rows$branch), rows$group)
    for (g in split(rows, in_group)) {
      if (length(unique(g$k)) != 1 || g$k[1] < 1 || g$k[1] > nrow(g)) {
        stop(sprintf("Requirement override for %s: group %s needs one k between 1 and its %d course(s)",
                     t, g$group[1], nrow(g)))
      }
    }
  }
  overrides
}

# Requirement of one course from its override rows: rows with no branch are
# clauses needed on every route, the rest form one branch per label.
override_requirement <- function(rows) {
  as_clauses <- function(r) {
    unname(lapply(split(r, r$group), function(g) list(sources = g$source, k = as.integer(g$k[1]))))
  }
  in_branch <- rows[!is.na(rows$branch), ]
  list(clauses = as_clauses(rows[is.na(rows$branch), ]),
       branches = unname(lapply(split(in_branch, in_branch$branch), as_clauses)))
}

# Requirement of one course from its prerequisite edges `e` and its wording.
#
# Returns list(clauses, branches, unsplit, unbranched): `clauses` must all hold;
# `branches` is a list of clause lists of which one must hold in full. `unsplit`
# and `unbranched` are TRUE when the wording could not be used and the merged
# fallback was applied.
course_requirement <- function(e, text) {
  every_path <- e$in_every_path %in% TRUE
  core <- e[every_path, ]
  alt <- e[!every_path, ]
  if (nrow(alt) == 0) {
    cl <- edge_clauses(core, text)
    return(list(clauses = cl$clauses, branches = list(),
                unsplit = cl$unsplit, unbranched = FALSE))
  }

  segments <- split_branches(text)
  cited <- lapply(segments, function(seg) intersect(codes_in_text(seg), e$source))
  if (is.null(segments) || !all(alt$source %in% unlist(cited))) {
    # Fallback: at least one of the branch courses.
    cl <- edge_clauses(core, text)
    return(list(clauses = c(cl$clauses, list(list(sources = alt$source, k = 1L))),
                branches = list(), unsplit = cl$unsplit, unbranched = TRUE))
  }

  # An in_every_path course cited inside every branch is an option shared by the
  # branches ("two of A, C, D or two of B, C, D"), so it belongs in each branch.
  # One cited in only some branches is just wording that follows the last
  # branch ("... or (b) B; and one of C, D") and applies to every route.
  in_all <- Reduce(intersect, cited)
  shared <- core$source[core$source %in% in_all]
  in_branch <- c(alt$source, shared)

  unsplit <- FALSE
  branches <- list()
  for (i in seq_along(segments)) {
    members <- e[e$source %in% intersect(cited[[i]], in_branch), ]
    if (nrow(members) == 0) next   # credits, standing, permission: not a route
    cl <- edge_clauses(members, segments[i])
    unsplit <- unsplit || cl$unsplit
    branches[[length(branches) + 1]] <- cl$clauses
  }

  cl <- edge_clauses(core[!core$source %in% shared, ], text)
  clauses <- cl$clauses
  if (length(branches) == 1) {   # only one branch names courses: no choice left
    clauses <- c(clauses, branches[[1]])
    branches <- list()
  }
  list(clauses = clauses, branches = branches,
       unsplit = unsplit || cl$unsplit, unbranched = FALSE)
}

# Clauses for edges that apply together (a whole course without branches, or one
# branch): one per required course, then one per one-of and two-of group.
# `text` is the wording those edges come from; it separates equal-size groups.
# Returns list(clauses, unsplit); unsplit is TRUE if groups had to stay merged.
edge_clauses <- function(e, text) {
  clauses <- lapply(e$source[e$requirement == "required"],
                    function(s) list(sources = s, k = 1L))
  unsplit <- FALSE
  for (rq in c("one_of", "two_of")) {
    sub <- e[e$requirement == rq, ]
    if (nrow(sub) == 0) next
    k <- if (rq == "two_of") 2L else 1L
    for (same_size in split(sub, sub$n_alternatives)) {
      size <- same_size$n_alternatives[1]
      groups <- list(same_size$source)
      if (nrow(same_size) > size) {
        # More edges than one group holds: several groups of this size.
        by_text <- split_option_groups(same_size$source, size, text)
        if (is.null(by_text)) unsplit <- TRUE else groups <- by_text
      }
      for (g in groups) {
        clauses[[length(clauses) + 1]] <- list(sources = g, k = min(k, length(g)))
      }
    }
  }
  list(clauses = clauses, unsplit = unsplit)
}

# Cut calendar wording into its whole-requirement alternatives:
#   "Either (a) X or (b) Y [or (c) Z]"   lettered, with or without "(" and "or"
#   "X; or Y"   "X. Or Y"                 sentence-level "or"
#   "Either X, or Y"                      comma "or", only if nothing else matched
# Text before the first letter is not part of any branch. Returns the branch
# texts, or NULL when fewer than two branches are found.
split_branches <- function(text) {
  if (is.na(text)) return(NULL)
  marks <- gregexpr("(?<![A-Za-z])\\(?[a-e]\\)", text, perl = TRUE)[[1]]
  if (length(marks) >= 2) {
    found <- gsub("[()]", "", regmatches(text, list(marks))[[1]])
    if (!identical(found, letters[seq_along(found)])) return(NULL)
    starts <- as.integer(marks)
    return(substring(text, starts, c(starts[-1] - 1L, nchar(text))))
  }
  for (separator in c("[;.]\\s*[Oo]r\\b", ",\\s*or\\b")) {
    parts <- strsplit(text, separator, perl = TRUE)[[1]]
    if (length(parts) >= 2) return(parts)
  }
  NULL
}

# Course codes cited in calendar wording, in order of first appearance.
# A bare number takes the subject before it: "CHEM 113 or 123" cites CHEM 123.
codes_in_text <- function(text) {
  if (is.na(text)) return(character(0))
  tokens <- regmatches(text, gregexpr("[A-Z]{2,4} [0-9]{3}\\b|\\b[0-9]{3}\\b", text))[[1]]
  codes <- character(0)
  subject <- NA_character_
  for (tok in tokens) {
    if (grepl(" ", tok, fixed = TRUE)) {
      subject <- sub(" .*", "", tok)
      codes <- c(codes, tok)
    } else if (!is.na(subject)) {
      codes <- c(codes, paste(subject, tok))
    }
  }
  unique(codes)
}

# Separate the option edges of one course that share n_alternatives = `size`
# into their real groups, using the order the calendar wording cites them in
# ("One of A, B and one of C, D" -> (A, B), (C, D)).
#
# Returns a list of source-code vectors, or NULL when the wording cannot be
# trusted: it does not cite every source, the sources do not fill whole groups,
# or a group would have another cited course in the middle of it.
split_option_groups <- function(sources, size, text) {
  cited <- codes_in_text(text)
  pos <- match(sources, cited)
  if (anyNA(pos) || length(sources) %% size != 0) return(NULL)
  ordered <- sources[order(pos)]
  groups <- unname(split(ordered, ceiling(seq_along(ordered) / size)))
  for (g in groups) {
    if (diff(range(match(g, cited))) != size - 1) return(NULL)
  }
  groups
}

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

clauses_hold <- function(clauses, avail) {
  for (cl in clauses) if (sum(avail[cl$src]) < cl$k) return(FALSE)
  TRUE
}

# Every always-required clause holds and, if the course has either/or branches,
# every clause of at least one branch holds.
requirement_satisfied <- function(req, t_i, avail) {
  if (!clauses_hold(req$clause_idx[[t_i]], avail)) return(FALSE)
  branches <- req$branch_idx[[t_i]]
  if (length(branches) == 0) return(TRUE)
  for (b in branches) if (clauses_hold(b, avail)) return(TRUE)
  FALSE
}

# Repeat until nothing changes: a course in `todo` becomes available once its
# requirement is satisfied by the currently available courses.
propagate_clauses <- function(req, avail, todo) {
  repeat {
    changed <- FALSE
    for (t_i in todo) {
      if (!avail[t_i] && requirement_satisfied(req, t_i, avail)) {
        avail[t_i] <- TRUE
        changed <- TRUE
      }
    }
    if (!changed) break
  }
  avail
}
