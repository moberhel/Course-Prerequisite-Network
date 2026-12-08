# This script does not call the UBC Grades API or change the existing pathway file.

input_path <- "output/tables/rq4_pathway_difficulty_shared.csv"
output_tables <- "output/tables"
output_figures <- "output/figures"

if (!file.exists(input_path)) stop("Missing ", input_path)
dir.create(output_tables, recursive = TRUE, showWarnings = FALSE)
dir.create(output_figures, recursive = TRUE, showWarnings = FALSE)

pathways <- read.csv(input_path, stringsAsFactors = FALSE, check.names = FALSE)
required <- c("Target_Course", "Pathway_ID", "Prerequisites", "Score_Status",
              "Average_Difficulty", "Min_Years_Used", "Number_of_Courses")
if (!all(required %in% names(pathways))) {
  stop("Missing columns: ", paste(setdiff(required, names(pathways)), collapse = ", "))
}

scored <- pathways[
  pathways$Score_Status == "complete" & !is.na(pathways$Average_Difficulty),
  , drop = FALSE
]
incomplete <- pathways[
  pathways$Score_Status != "complete" | is.na(pathways$Average_Difficulty),
  , drop = FALSE
]
if (!nrow(scored)) stop("No fully scored pathways found")

# Scores are 100 minus estimated historical median, averaged across prerequisites.
# A pathway with missing course scores is not treated as fully observed.
scores <- scored$Average_Difficulty
quant <- quantile(scores, c(0.25, 0.75), names = FALSE)
summary_stats <- data.frame(
  Target_Courses = length(unique(pathways$Target_Course)),
  Unique_Pathways = nrow(pathways),
  Complete_Pathways = nrow(scored),
  Incomplete_Pathways = nrow(incomplete),
  Mean_Difficulty = round(mean(scores), 4),
  Median_Difficulty = round(median(scores), 4),
  SD_Difficulty = round(sd(scores), 4),
  Q1_Difficulty = round(quant[1], 4),
  Q3_Difficulty = round(quant[2], 4),
  Min_Difficulty = min(scores),
  Max_Difficulty = max(scores),
  stringsAsFactors = FALSE
)
write.csv(
  summary_stats,
  file.path(output_tables, "rq4_overall_statistics_shared.csv"),
  row.names = FALSE
)

# Export complete pathways from lowest to highest score. Ties receive the same rank.
ranked <- scored[order(scored$Average_Difficulty, scored$Target_Course,
                       scored$Prerequisites), , drop = FALSE]
ranked$Overall_Rank <- as.integer(rank(ranked$Average_Difficulty, ties.method = "min"))

write.csv(
  ranked,
  file.path(output_tables, "rq4_easiest_to_hardest_shared.csv"),
  row.names = FALSE,
  na = ""
)
write.csv(
  incomplete,
  file.path(output_tables, "rq4_incomplete_pathways_shared.csv"),
  row.names = FALSE,
  na = ""
)

limited <- scored[is.na(scored$Min_Years_Used) | scored$Min_Years_Used < 5, , drop = FALSE]
write.csv(
  limited,
  file.path(output_tables, "rq4_limited_history_pathways_shared.csv"),
  row.names = FALSE,
  na = ""
)

# Summarize all target courses, including targets with no complete pathways.
targets <- sort(unique(pathways$Target_Course))
target_summary <- do.call(rbind, lapply(targets, function(target) {
  all_rows <- pathways[pathways$Target_Course == target, , drop = FALSE]
  valid <- all_rows[all_rows$Score_Status == "complete" &
                      !is.na(all_rows$Average_Difficulty), , drop = FALSE]
  if (!nrow(valid)) {
    return(data.frame(
      Target_Course = target,
      Total_Pathways = nrow(all_rows),
      Complete_Pathways = 0L,
      Incomplete_Pathways = nrow(all_rows),
      Best_Difficulty = NA_real_,
      Worst_Difficulty = NA_real_,
      Difficulty_Gap = NA_real_,
      Tied_Best = 0L,
      Best_Pathways = "",
      Best_Implied_Historical_Median = NA_real_,
      All_Pathways_Complete = FALSE,
      stringsAsFactors = FALSE
    ))
  }

  best <- min(valid$Average_Difficulty)
  worst <- max(valid$Average_Difficulty)
  selected <- valid[valid$Average_Difficulty == best, , drop = FALSE]

  data.frame(
    Target_Course = target,
    Total_Pathways = nrow(all_rows),
    Complete_Pathways = nrow(valid),
    Incomplete_Pathways = nrow(all_rows) - nrow(valid),
    Best_Difficulty = best,
    Worst_Difficulty = worst,
    Difficulty_Gap = round(worst - best, 4),
    Tied_Best = nrow(selected),
    Best_Pathways = paste(selected$Prerequisites, collapse = " | "),
    Best_Implied_Historical_Median = round(100 - best, 4),
    All_Pathways_Complete = nrow(valid) == nrow(all_rows),
    stringsAsFactors = FALSE
  )
}))
target_summary <- target_summary[order(-target_summary$Difficulty_Gap,
                                       target_summary$Target_Course), , drop = FALSE]

write.csv(
  target_summary,
  file.path(output_tables, "rq4_target_comparison_shared.csv"),
  row.names = FALSE,
  na = ""
)

best_rows <- scored[scored$Is_Lowest_Observed_Difficulty, , drop = FALSE]
write.csv(
  best_rows,
  file.path(output_tables, "rq4_best_observed_pathways_shared.csv"),
  row.names = FALSE,
  na = ""
)

# A course-level percentage distribution: ONE lowest observed score per target.
# This avoids giving extra weight to targets that have many alternate pathways.
valid_targets <- target_summary[!is.na(target_summary$Best_Difficulty), , drop = FALSE]
if (!nrow(valid_targets)) stop("No target-course scores available")

breaks <- seq(0, 105, by = 5)
labels <- paste0(head(breaks, -1), " to <", tail(breaks, -1))
classified <- cut(valid_targets$Best_Difficulty, breaks = breaks,
                  right = FALSE, include.lowest = TRUE, labels = labels)
if (any(is.na(classified))) stop("Some difficulty scores fall outside the 0-100 scale")

counts <- as.integer(table(classified))
share <- data.frame(
  Difficulty_Band = labels,
  Target_Courses = counts,
  Proportion = counts / nrow(valid_targets),
  Percentage = round(100 * counts / nrow(valid_targets), 2),
  stringsAsFactors = FALSE
)
write.csv(
  share,
  file.path(output_tables, "rq4_best_pathway_difficulty_bands_shared.csv"),
  row.names = FALSE
)

# Figure 1: percentage of target courses by their lowest scored pathway.
visible <- share[share$Target_Courses > 0, , drop = FALSE]
png(file.path(output_figures, "rq4_best_pathway_percentage_distribution_shared.png"),
    width = 1350, height = 850, res = 150)
par(mar = c(8, 5, 4, 2))
positions <- barplot(visible$Percentage, names.arg = visible$Difficulty_Band,
                     col = "#8bb9ce", border = "white", las = 2,
                     ylim = c(0, max(visible$Percentage) * 1.17),
                     ylab = "Percentage of target courses (%)",
                     main = "Lowest observed pathway difficulty across target courses")
text(positions, visible$Percentage, labels = paste0(visible$Percentage, "%"),
     pos = 3, cex = 0.75)
mtext("Difficulty band (0-100; lower score = higher historical grades)",
      side = 1, line = 6.5)
dev.off()

# Figure 2: target courses with the largest differences among scored alternatives.
spread <- target_summary[!is.na(target_summary$Difficulty_Gap) &
                           target_summary$Complete_Pathways >= 2, , drop = FALSE]
spread <- head(spread[order(-spread$Difficulty_Gap, spread$Target_Course), , drop = FALSE], 15)

if (nrow(spread)) {
  png(file.path(output_figures, "rq4_largest_pathway_gaps_by_course_shared.png"),
      width = 1350, height = 980, res = 150)
  par(mar = c(5, 9, 4, 2))
  barplot(rev(spread$Difficulty_Gap), names.arg = rev(spread$Target_Course),
          horiz = TRUE, las = 1, col = "#8bb9ce", border = "white",
          xlim = c(0, max(spread$Difficulty_Gap) * 1.13),
          xlab = "Difference between highest and lowest scored pathway",
          main = "Largest differences between prerequisite alternatives")
  dev.off()
}

# Figure 3: a course-level bar chart of 20 target courses with lowest observed scores.
lowest_targets <- head(valid_targets[
  order(valid_targets$Best_Difficulty, valid_targets$Target_Course), , drop = FALSE
], 20)

png(file.path(output_figures, "rq4_lowest_difficulty_by_course_shared.png"),
    width = 1350, height = 1100, res = 150)
par(mar = c(5, 9, 4, 2))
barplot(rev(lowest_targets$Best_Difficulty),
        names.arg = rev(lowest_targets$Target_Course),
        horiz = TRUE, las = 1, col = "#8bb9ce", border = "white",
        xlim = c(0, max(lowest_targets$Best_Difficulty) * 1.15),
        xlab = "Lowest observed pathway difficulty score",
        main = "20 target courses with the lowest observed pathway scores")
dev.off()

cat("\nOverall statistics:\n")
print(summary_stats, row.names = FALSE)

cat("\nLowest observed score across target courses:\n")
cat("Mean:", round(mean(valid_targets$Best_Difficulty), 2),
    "Median:", round(median(valid_targets$Best_Difficulty), 2), "\n")

cat("\nTarget-course difficulty percentages:\n")
print(visible, row.names = FALSE)

cat("\n15 largest differences:\n")
print(spread[, c("Target_Course", "Best_Difficulty", "Worst_Difficulty",
                 "Difficulty_Gap")], row.names = FALSE)

cat("\nOutputs saved in", output_tables, "and", output_figures, "\n")
cat("Saved:", file.path(output_tables, "rq4_overall_statistics_shared.csv"), "\n")
cat("Saved:", file.path(output_tables, "rq4_easiest_to_hardest_shared.csv"), "\n")
cat("Saved:", file.path(output_tables, "rq4_incomplete_pathways_shared.csv"), "\n")
cat("Saved:", file.path(output_tables, "rq4_limited_history_pathways_shared.csv"), "\n")
cat("Saved:", file.path(output_tables, "rq4_target_comparison_shared.csv"), "\n")
cat("Saved:", file.path(output_tables, "rq4_best_observed_pathways_shared.csv"), "\n")
cat("Saved:", file.path(output_tables, "rq4_best_pathway_difficulty_bands_shared.csv"), "\n")
cat("Saved:", file.path(output_figures, "rq4_best_pathway_percentage_distribution_shared.png"), "\n")
cat("Saved:", file.path(output_figures, "rq4_largest_pathway_gaps_by_course_shared.png"), "\n")
cat("Saved:", file.path(output_figures, "rq4_lowest_difficulty_by_course_shared.png"), "\n")
cat("Note: best means lowest observed score among fully scored pathways;\n")
cat("eligibility restrictions and course-offering schedules are not evaluated here.\n")
