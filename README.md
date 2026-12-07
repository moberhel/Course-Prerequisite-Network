# UBCO prerequisite data (COSC 421 project)

## Running the analysis
Run every script from the repository root (R 4.x, package `igraph`).

All research-question scripts build the network the same way, through `R/00_load_network.R`:

```r
source("R/00_load_network.R")
course_data <- load_course_data()          # cleaned node + edge tables
g <- build_prereq_graph(course_data)       # prerequisite -> course graph (2,041 nodes, 3,363 edges)
g_all <- build_prereq_graph(course_data, c("prereq", "coreq", "recommended"))
write.csv(tbl, output_path("tables", "rq1_top10.csv"), row.names = FALSE)
ggsave(output_path("figures", "rq1_network.png"))
```

What the loader adds on top of the raw CSVs:
- True/False columns become logicals; `standing_required` is normalised (`3rd` -> `third`).
- `nodes$retired` (56 legacy codes) and `nodes$upper_level` (300+ and in the current calendar).
- `edges$share` = k / `n_alternatives` (a "two of 13" edge counts 2/13; `weight` is left unchanged).
- `edges$option_weight` = how much of the target course's requirement one edge accounts for: `share`, divided by `alt_paths_in_course` when `in_every_path` is false; 0 for recommended edges. A required edge is 1, one of 4 is 0.25, and one of 2 inside one of 2 "either (a) or (b)" alternatives is 0.25.
- Checks that every edge endpoint exists and that there are no duplicate edges of the same type and no self-loops.
- `course_data$requirement_overrides`: the hand-written requirements in `Data/ubco_requirement_overrides.csv` (see below).

Prerequisite logic (AND/OR) for removal and pathway questions lives in `R/01_requirements.R`:

```r
source("R/01_requirements.R")
req <- build_requirement_clauses(course_data)   # each course's requirement as clauses
course_clauses(req, "MATH 200")                 # list of (sources, k): need k of sources, for every clause
course_branches(req, "BIOL 204")                # "either (a) or (b)": list of branches, each a list of clauses
baseline <- reachable_courses(req)              # which courses can be taken at all
blocked <- removal_impact(req, "MATH 100", baseline)   # TRUE for courses lost without MATH 100
```

- A required edge is a clause of one course; a "one of" group needs 1 of its courses and a "two of" group needs 2. A course is satisfied when every clause from `course_clauses()` holds and, for an "either (a) or (b)" requirement, every clause of at least one branch from `course_branches()` holds (BIOL 204: BIOL 125, or both BIOL 117 and BIOL 122).
- The edge table does not say which options belong together. Options with different `n_alternatives` are different groups. Several groups of the same size on one course ("one of A, B and one of C, D", 79 courses) are separated by the order `prereq_text` cites the courses in; if the wording does not account for every option, the groups stay merged and `build_requirement_clauses()` warns with the course code (no course in the current data needs this).
- The edge table does not say which "either (a) or (b)" branch an edge is in, so branches are read from `prereq_text` too (lettered "(a) ... (b) ..." alternatives, or "; or" / ". or" / ", or" between them). If the wording cannot be used, the course needs at least one of its branch courses and `build_requirement_clauses()` warns with the course code (no course in the current data needs this).
- A branch that names no course (credits, standing, permission or a high-school course, as in "6 credits of HIST; or HIST 116") is not counted as a route; if only one branch names courses, those courses are required. 82 of the 115 either/or courses have such a branch, so their blocking can be overstated.
- The edge table has one row per prerequisite, so it cannot express a prerequisite that is required in one branch and an option in another. The two courses where that happens (COSC 310, EESC 301) are written out in full in `Data/ubco_requirement_overrides.csv`, and `build_requirement_clauses()` uses that in place of the edges. An override must name exactly the course's prerequisite edges, or the build stops with an error.
- Retired codes count as always available. Standing, permission, credit-count and program restrictions are not modelled, so blocking counts are a lower bound except for the either/or courses above.

Generated tables and figures go in `output/tables/` and `output/figures/`.

Tests (base R, no extra packages):
- `Rscript tests/test_load_network.R`
- `Rscript tests/test_requirements.R`

## Research questions
- RQ1: Run `Rscript RQ1/RQ1_network_analysis.R` to generate centrality tables and figures.
- RQ2: Run `Rscript RQ2/RQ2_network_analysis.R` to generate access-constraint tables and figures.
- RQ3: Run `Rscript RQ3/RQ3_network_analysis.R` to generate interdisciplinary-bridge tables and figures.

Source: UBC Okanagan Academic Calendar, Course Descriptions (https://okanagan.calendar.ubc.ca/course-descriptions). Collection date is not recorded here.

## Files
- `Data/ubco_courses_nodes.csv` - 2,041 courses across 71 subjects (node table). 1,985 are in the current calendar; 56 are retired/legacy codes kept because other courses still cite them (blank title, `in_current_calendar = False`). Undergraduate only apart from 2 NRSG 500-level codes.
- `Data/ubco_prereq_edges.csv` - 3,703 directed edges, `source` -> `target` (edge table, ready for igraph): 3,363 prereq, 241 coreq, 99 recommended.

- `Data/ubco_requirement_overrides.csv` - full requirements for the courses the edge table cannot express (COSC 310, EESC 301), 17 rows.

## Nodes columns (`ubco_courses_nodes.csv`)
- `course`, `subject`, `subject_name`, `number`, `level`, `title`, `in_current_calendar`
- `prereq_text` / `coreq_text`: calendar wording, verbatim
- `standing_required`: second | third | fourth when a year standing is required
- `permission_required`: instructor/department permission
- `program_restricted`: limited to specific programs
- `credit_count_required`: needs "N credits of ..." (not expressible as edges)

## Edges columns (`ubco_prereq_edges.csv`)
- `type`: prereq | coreq | recommended
- `requirement`: required | one_of | two_of | recommended
- `n_alternatives`: number of courses in the same option group (blank for recommended)
- `weight`: 1 / `n_alternatives` (0 for recommended); for `two_of` this is still 1/n
- `hard_requirement`: true only for a lone, mandatory prerequisite
- `in_every_path`: false when the course has whole-requirement alternatives ("either (a)... or (b)...") and this edge is not in all of them
- `alt_paths_in_course`: number of whole-requirement alternatives for the target
- `min_grade`: minimum grade attached to the edge, when stated
- `source_subject`, `target_subject`, `cross_department`, `source_level`, `target_level`, `source_in_calendar`

Column meanings were inferred from the data, not from documentation of the generating script.

## Requirement overrides columns (`ubco_requirement_overrides.csv`)
One row per course in a group. A course is satisfied when every group with a blank `branch` is met and, if it has branches, every group of at least one branch is met.
- `course`: the course whose requirement is written out
- `branch`: branch label (`a`, `b`, ...) for an "either (a) or (b)" alternative; blank when the group is needed on every route
- `group`: group number within the course and branch
- `k`: how many of the group's courses are needed (1 for "one of" or a single required course, 2 for "two of")
- `source`: a course in the group

Example, COSC 310 ("Either (a) COSC 210 and one of COSC 222, COSC 223 or (b) third-year standing and one of COSC 210, COSC 222, COSC 223"): branch `a` has group 1 = COSC 210 and group 2 = COSC 222, COSC 223; branch `b` has group 1 = all three. Every `k` is 1.

## Known limitations
- No `credits` column and no "credit for only one of" (exclusion) information.
- Requirements that name a range or a pool rather than specific courses cannot be edges. They appear only in `prereq_text`: POLI 429 ("POLI 310-329"), POLI 449 ("POLI 330-349"), POLI 469 ("POLI 350-369"), INDG 481 / INDG 495 ("INDG 200- or 300-level"), EDUC 100 (ENGL 009 placement alternative), plus all `credit_count_required`, `standing_required` and `permission_required` conditions.
- `standing_required` mixes `third` and `3rd` (`3rd` is used by FREN 344, MDST 499 and PHYS 336); normalise before grouping.
- 56 retired codes appear as nodes with no title or requirements; their own prerequisites are unknown.
- Hand-parsed from calendar text: spot-check before final analysis. Automated checks: no duplicate or self-loop edges, every edge endpoint exists as a node, and every course code cited in `prereq_text` / `coreq_text` has an edge (except the range cases above).
