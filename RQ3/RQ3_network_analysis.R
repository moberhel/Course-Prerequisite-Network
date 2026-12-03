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

# Louvain communities on the undirected graph of courses with at least one
# prerequisite link (the 604 isolated courses would each be their own community).
# Communities are numbered by size, 1 = largest. Fixed seed: Louvain is randomised.
connected <- induced_subgraph(g, degree(g) > 0)
undirected <- as_undirected(connected, mode = "collapse")
set.seed(421)
louvain <- cluster_louvain(undirected, weights = NA)
size_order <- rank(-sizes(louvain), ties.method = "first")
community <- setNames(rep(NA_integer_, vcount(g)), V(g)$name)
community[V(connected)$name] <- size_order[membership(louvain)]
participation_community <- participation(community)

communities <- do.call(rbind, lapply(sort(unique(na.omit(community))), function(k) {
  counts <- sort(table(subject[community %in% k]), decreasing = TRUE)
  data.frame(
    community = k,
    courses = sum(counts),
    subjects = length(counts),
    main_subject = names(counts)[1],
    main_subject_share = as.numeric(counts[1]) / sum(counts),
    subject_mix = paste(names(counts), counts, collapse = ", ")
  )
}))
write.csv(communities, output_path("tables", "rq3_communities.csv"), row.names = FALSE)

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
  community = community[current$course],
  participation_community = participation_community[current$course],
  stringsAsFactors = FALSE
)
# Bridge score: mean percentile rank (0 = lowest, 1 = highest) of how much of
# other departments' requirements a course accounts for and how many other
# departments it feeds. Participation is reported but not scored: it is high for
# any low-degree course whose few links are split evenly, and it would count
# breadth twice.
bridge_measures <- c("cross_dept_out_weighted", "subjects_unlocked")
results$bridge_score <- rowMeans(sapply(
  results[bridge_measures],
  function(x) (rank(x) - 1) / (length(x) - 1)
))
results <- results[order(-results$bridge_score), ]
results$bridge_rank <- seq_len(nrow(results))
write.csv(results, output_path("tables", "rq3_bridge_courses.csv"), row.names = FALSE)

cat("Network:", vcount(g), "courses,", ecount(g), "prerequisite edges\n")
cat("Cross-department edges:", nrow(cross), "of", ecount(g),
    sprintf("(%.1f of %.1f requirement-equivalents)\n",
            sum(cross$option_weight), sum(edges$option_weight)))
cat("Current courses with a cross-department dependent:", sum(results$cross_dept_out > 0), "\n")
cat("\nTop 15 bridge courses:\n")
print(head(results[, c("bridge_rank", "course", bridge_measures, "community", "bridge_score")], 15),
      row.names = FALSE)
cat("Louvain:", length(louvain), "communities among", vcount(connected),
    "connected courses; modularity", round(modularity(louvain), 3), "\n")
cat("Modularity of the subject partition:",
    round(modularity(undirected, as.integer(factor(V(connected)$subject)), weights = NA), 3),
    "; NMI between communities and subjects:",
    round(compare(membership(louvain), as.integer(factor(V(connected)$subject)), "nmi"), 3), "\n")
