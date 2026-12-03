# COSC 421 - Research Question 3
# Which courses act as interdisciplinary bridges between departments?

# Run from the repository root: Rscript RQ3/RQ3_network_analysis.R

library(igraph)
library(ggplot2)
source("R/00_load_network.R")

course_data <- load_course_data()
g <- build_prereq_graph(course_data)
nodes <- course_data$nodes
edges <- as_data_frame(g, what = "edges")
cross <- edges[edges$cross_department, ]

# Cross-department links per course. Weighted counts use option_weight, so a
# course that is one of 13 accepted options counts 1/13 of each requirement.
is_cross <- as.numeric(E(g)$cross_department)
cross_out <- strength(g, mode = "out", weights = is_cross)
cross_out_weighted <- strength(g, mode = "out", weights = is_cross * E(g)$option_weight)
cross_in <- strength(g, mode = "in", weights = is_cross)
subjects_unlocked <- tapply(cross$target_subject, factor(cross$from, levels = V(g)$name),
                            function(s) length(unique(s)), default = 0)

# Participation coefficient: 1 - sum over modules of (edges to that module /
# degree)^2, over in- and out-edges. 0 = every neighbour in one module.
participation <- function(module) {
  neighbour_module <- table(factor(c(edges$from, edges$to), levels = V(g)$name),
                            module[c(edges$to, edges$from)])
  p <- 1 - rowSums((neighbour_module / rowSums(neighbour_module))^2)
  p[is.na(p)] <- 0
  p
}
subject <- setNames(V(g)$subject, V(g)$name)
participation_subject <- participation(subject)

subject_links <- aggregate(
  cbind(edges = 1, requirement_equivalents = option_weight) ~ source_subject + target_subject,
  data = cross, FUN = sum
)
subject_links <- subject_links[order(-subject_links$requirement_equivalents), ]
write.csv(subject_links, output_path("tables", "rq3_subject_links.csv"), row.names = FALSE)

# Retired codes stay in the graph but cannot be taken, so they are not ranked.
current <- nodes[nodes$in_current_calendar, ]
results <- data.frame(
  course = current$course,
  subject = current$subject,
  level = current$level,
  title = current$title,
  cross_dept_out = as.integer(cross_out[current$course]),
  cross_dept_out_weighted = cross_out_weighted[current$course],
  subjects_unlocked = as.integer(subjects_unlocked[current$course]),
  cross_dept_in = as.integer(cross_in[current$course]),
  participation_subject = participation_subject[current$course],
  stringsAsFactors = FALSE
)
results <- results[order(-results$cross_dept_out_weighted), ]
write.csv(results, output_path("tables", "rq3_bridge_courses.csv"), row.names = FALSE)

cat("Network:", vcount(g), "courses,", ecount(g), "prerequisite edges\n")
cat("Cross-department edges:", nrow(cross), "of", ecount(g),
    sprintf("(%.1f of %.1f requirement-equivalents)\n",
            sum(cross$option_weight), sum(edges$option_weight)))
cat("Current courses with a cross-department dependent:", sum(results$cross_dept_out > 0), "\n")
