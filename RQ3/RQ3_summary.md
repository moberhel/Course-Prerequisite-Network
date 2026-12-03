# RQ3 - Which courses act as interdisciplinary bridges between departments?

**Scope.** 2,041 courses and 3,363 prerequisite edges from the shared UBCO network loader (`type == "prereq"` only). Edges go prerequisite -> course. A "department" is a subject code. 932 edges (27.7%) link two different subjects; weighted by `option_weight`, that is 444.2 of 1,654.2 requirement-equivalents (26.9%). Rankings cover the 1,985 current-calendar courses. Retired codes stay in the graph because later courses cite them, but they cannot be taken.

## Method
All calculations run in `RQ3_network_analysis.R` using the shared loader. The measures follow the plan in the progress report and proposal: cross-department degree, cross-department proportion, interdepartmental connections, participation coefficient and Louvain communities.

1. **Cross-department links per course.** `cross_dept_out` is the number of courses in other subjects that list the course as a prerequisite. `cross_dept_out_weighted` weights each link by `option_weight`, as RQ1 does, so a course that is one of 10 accepted options counts 1/10. `subjects_unlocked` is the number of distinct other subjects among those courses. `cross_dept_in` counts prerequisites from other subjects.
2. **Cross-department proportion**: cross-department prerequisite links / all prerequisite links, counting in- and out-edges, so courses with different numbers of links can be compared. `cross_dept_proportion` counts edges; `cross_dept_proportion_weighted` weights both sides by `option_weight`. Courses with no prerequisite links are NA, not 0.
3. **Participation coefficient** over subjects, using in- and out-edges, unweighted: 1 - Σ (edges to subject s / degree)². 0 means all of a course's links stay in one subject; values near 1 mean they spread evenly across many.
4. **Louvain communities** on the undirected graph of the 1,437 courses with at least one prerequisite link, unweighted, with a fixed seed. The 604 courses with no prerequisite links are left out, because each would be a community of one. A second participation coefficient (`participation_community`) uses these communities instead of subjects.
5. **Subject links**: cross-department edges and requirement-equivalents for every pair of subjects (`rq3_subject_links.csv`).
6. **Bridge score**: mean percentile rank (0 = lowest, 1 = highest) of `cross_dept_out_weighted` and `subjects_unlocked`.

**Why participation is not in the bridge score.** A first version averaged all three measures. Checked against the data, it ranked BIOL 131 and BIOL 133 at #110 and #114. Those two courses carry the most cross-department requirement weight of any course (21.0 and 18.0, mostly NRSG requirements). Meanwhile APSC 201, with 2 cross-department links, ranked #24. Participation is high for any course whose few links are split evenly, and together with `subjects_unlocked` it counted breadth twice. With the two-measure score, BIOL 131 and BIOL 133 rank #20 and #21 and APSC 201 ranks #47. Participation is still reported for each course. Cross-department proportion is left out of the score for a similar reason: a course whose one or two links all cross departments scores 1 (see Key findings).

## Key findings
The full ranking is in `output/tables/rq3_bridge_courses.csv`.

| Rank | Course | Cross-dept dependents | Weighted | Other subjects | Participation | Community |
|---|---|---:|---:|---:|---:|---:|
| 1 | MATH 101 | 26 | 12.04 | 7 | 0.807 | 2 |
| 2 | MATH 100 | 23 | 10.88 | 9 | 0.854 | 2 |
| 3 | MATH 103 | 21 | 9.54 | 6 | 0.763 | 2 |
| 4 | MATH 116 | 16 | 7.62 | 5 | 0.777 | 2 |
| 5 | STAT 230 | 18 | 6.12 | 6 | 0.823 | 6 |
| 6 | SUST 104 | 18 | 6.67 | 5 | 0.630 | 4 |
| 7 | PHYS 121 | 11 | 5.25 | 6 | 0.669 | 2 |
| 8 | PHYS 122 | 11 | 5.25 | 6 | 0.669 | 2 |
| 9 | STAT 205 | 14 | 5.08 | 4 | 0.727 | 6 |
| 10 | APSC 253 | 9 | 7.67 | 3 | 0.583 | 1 |

- **First-year math and statistics are the main bridges.** Six of the top 15 are MATH courses and three are STAT. MATH 100 feeds the most other subjects (9) and has the highest participation coefficient of any course (0.854). STAT 230 (6 subjects, participation 0.823) is a prerequisite in BIOL, DATA, ECON, COSC, CHEM and EESC, but never as the sole mandatory prerequisite.
- **Bridges also exist outside the sciences.** SUST 104 (#6) feeds GEOG, ANTH, GWST, CULT and PHIL. FILM 100 (#13) feeds DIHU, ENGL and CULT.
- **Only 202 of 1,985 current courses are a prerequisite for anything in another subject, and 39 feed three or more other subjects.** Bridging is concentrated in a small set of first- and second-year courses.
- **Some strong links run to a single department.** BIOL 131 and BIOL 133 (#20, #21) are the sole mandatory prerequisite for every one of their NRSG and HINT dependents (21 and 18 courses). HINT 231 (#22) is mandatory for 11 of its 12, nearly all in NRSG. MGMT 100 and MGMT 110 (#68, #69) each have 18 cross-department dependents, all in COMM. These courses tie two programs together rather than connecting many departments.
- **A handful of subject pairs carry most of the cross-department weight.** APSC -> ENGR (54.5 requirement-equivalents), BIOL -> NRSG (43.0), MGMT -> COMM (39.5), MATH -> PHYS (28.3) and HMKN -> HES (24.5) make up 42.7% of the weight across all 126 subject pairs. Several are subject codes within one faculty (APSC/ENGR, MGMT/COMM, HMKN/HES).
- **Courses that draw on other departments are a different group.** EESC 398 (12) and CORH 204, 205, 206, 210 and 216 (10 each) have the most cross-department prerequisites. That is mostly because they accept any one of the first-year ENGL courses, so these counts are inflated by alternatives in the same way as RQ1's raw out-degree.
- **Most courses have no cross-department links, and proportion favours courses with few links.** Of the 1,386 current courses with a prerequisite link, 546 (39.4%) have at least one cross-department link and 840 have none. Among the 546, the median proportion is 0.5. 86 courses have proportion 1, and 52 of those have only one or two links. 70 of the 86 have only prerequisites from other departments and no dependents (EESC 398 and CORH 206, 210 and 216, for example). Strong bridges sit below them: STAT 230 (0.958), BIOL 133 (0.947), BIOL 131 (0.913), MATH 101 (0.839) and MATH 100 (0.793) each have 86-114 courses with a higher proportion. Proportion and participation agree broadly (Spearman 0.84), but proportion does not penalise links that all go to one department: BIOL 131 and BIOL 133 are #89 and #88 by proportion and #436 and #449 by participation. The option-weighted proportion is almost the same as the unweighted one (correlation 0.99).

**Communities.** Louvain finds 62 communities among the 1,437 connected courses, with modularity 0.877. The subject partition scores 0.666, and the two partitions agree only partly (NMI 0.803). So prerequisite structure groups courses differently from subject codes. 20 communities mix subjects, and in 9 of them no subject makes up 60% of the courses. The largest mixed communities (`rq3_communities.csv`):

| Community | Courses | Main subject (share) | Subject mix |
|---|---:|---|---|
| 2 | 116 | MATH (32%) | MATH 37, PHYS 32, CHEM 21, ECON 10, STAT 5, ... |
| 6 | 99 | COSC (39%) | COSC 39, BIOL 16, ENGR 11, DATA 7, CMPE 6, STAT 5, ... |
| 8 | 81 | VISA (40%) | VISA 32, CRWR 19, THTR 13, MDST 7, FILM 5, CULT 4, ENGL 1 |
| 4 | 100 | GEOG (47%) | GEOG 47, EESC 32, SUST 11, GWST 3, ... |
| 9 | 76 | BIOL (51%) | BIOL 39, CHEM 19, BIOC 16, EESC 1, FWSC 1 |
| 3 | 112 | POLI (59%) | POLI 66, HIST 39, PHIL 5, SOCI 2 |

### Figures

![Courses that bridge the most departments](../output/figures/rq3_top_bridge_courses.png)

*Figure 1. Top 15 bridge courses by option-weighted cross-department dependents, labelled with the number of other subjects they feed.*

![Cross-department prerequisite links](../output/figures/rq3_subject_links.png)

*Figure 2. Requirement-equivalents between the 15 subjects with the most cross-department weight. A few pairs (APSC -> ENGR, BIOL -> NRSG, MGMT -> COMM, MATH -> PHYS, HMKN -> HES) dominate.*

![Subject mix of the largest Louvain communities](../output/figures/rq3_communities.png)

*Figure 3. Subject mix of the 12 largest communities. Communities 2, 6 and 8 combine several subjects.*

## Interpretation
- For degree planning, the bridge courses are the ones that keep options open in other departments. MATH 100, MATH 101 and STAT 230 are each a prerequisite in 6-9 other subjects.
- Mixed communities point to subject combinations that share prerequisites and so are natural candidates for minors or double majors: MATH with PHYS, CHEM and ECON; COSC with BIOL, DATA and ENGR; VISA with CRWR, THTR, MDST and FILM; GEOG with EESC and SUST; POLI with HIST.
- Participation describes a course's role better than its importance. A high value with few links (for example APSC 201) means the course sits between two subjects, not that many courses depend on it.

## Limitations
- Subject codes stand in for departments. Some cross-subject links are within one faculty or program (APSC/ENGR, MGMT/COMM, HMKN/HES), so they overstate how interdisciplinary the network is.
- `option_weight` splits a requirement evenly among its options; the calendar does not say which option students take.
- Louvain is randomised and ignores edge direction. The script fixes the seed so results are reproducible, but a different seed can split or merge some communities.
- Participation and cross-department proportion count both prerequisites and dependents, so they mix "draws on other subjects" with "feeds other subjects". `cross_dept_out` and `cross_dept_in` separate the two. Participation is unweighted.
- The 604 courses with no prerequisite links cannot appear as bridges.
- Standing, permission, credit-count and program-restriction conditions are not edges.

## Files
`RQ3_network_analysis.R` · `output/tables/rq3_bridge_courses.csv` · `output/tables/rq3_subject_links.csv` · `output/tables/rq3_communities.csv` · `output/figures/rq3_top_bridge_courses.png` · `output/figures/rq3_subject_links.png` · `output/figures/rq3_communities.png`
