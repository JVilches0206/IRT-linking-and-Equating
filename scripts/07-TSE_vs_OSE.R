# 07_compare_equating_methods.R
# Comparing True-Score and Observed-Score Equating

# 1. Project setup
source("scripts/00-setup.R")

# 2. Load true-score equating results
tse_file <- list.files(project_paths$equating, pattern = "true_score.*\\.rds$",
                       full.names = TRUE, ignore.case = TRUE)

tse_file

# 3. Load observed-score equating results
ose_file <- file.path(project_paths$equating, "observed_score_equating_results.rds")
ose_file

# 4. Read saved results
tse_analysis <- readRDS(tse_file)
ose_analysis <- readRDS(ose_file)

# 5. Inspect result structures
names(tse_analysis)
names(ose_analysis)

# 6. Inspect true-score equating results

str(tse_analysis)

psych::headTail(tse_analysis, top = 5, bottom = 5)

# 7. Inspect observed-score equating results

str(ose_analysis$ose_comparison)

psych::headTail(ose_analysis$ose_comparison, top = 5,bottom = 5)

# 8. Calculate method disagreement for true-score equating

tse_method_range <- tse_analysis %>%
  group_by(Revised_True_Score) %>%
  summarise(
    Method_Range = max(Original_True_Score) - min(Original_True_Score),
    Method_SD = sd(Original_True_Score),
    .groups = "drop"
  )

# 9. Compare method disagreement across equating approaches

# Restrict OSE to the common score range
ose_method_range <- ose_analysis$ose_comparison %>%
  filter(Test2 >= 3, Test2 <= 38) %>%
  select(
    Revised_Score = Test2,
    Method_Range,
    Method_SD
  )

# Standardize the score variable names
tse_disagreement <- tse_method_range %>%
  mutate(
    Revised_Score = Revised_True_Score,
    Equating = "True-score"
  ) %>%
  select(Revised_Score, Method_Range, Method_SD, Equating)

ose_disagreement <- ose_method_range %>%
  mutate(Equating = "Observed-score")

disagreement_comparison <- bind_rows(
  tse_disagreement,
  ose_disagreement
) %>%
  arrange(Revised_Score, Equating)

# 10. Summarize method disagreement by equating approach

disagreement_summary <- disagreement_comparison %>%
  group_by(Equating) %>%
  summarise(
    Mean_Range = mean(Method_Range),
    Median_Range = median(Method_Range),
    Max_Range = max(Method_Range),
    Mean_SD = mean(Method_SD),
    Median_SD = median(Method_SD),
    Max_SD = max(Method_SD),
    .groups = "drop"
  )

disagreement_summary

# 11. Difference in method disagreement by score

disagreement_by_score <- disagreement_comparison %>%
  select(Revised_Score, Equating, Method_Range) %>%
  tidyr::pivot_wider(
    names_from = Equating,
    values_from = Method_Range
  ) %>%
  mutate(
    Range_Difference = `True-score` - `Observed-score`
  )

psych::headTail(disagreement_by_score, top = 6, bottom = 6)

# 12. Plot difference in method disagreement

disagreement_plot <- ggplot(disagreement_by_score, aes(x = Revised_Score, y = Range_Difference)) +
  geom_hline(yintercept = 0, linetype = "dashed") + geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(title = "Method Disagreement: True- vs. Obeserved-Score Equating",
       subtitle = "Positive values indicate greater disagreement for true-score equating",
       x = "Revised-form score",
       y = "TSE range - OSE range") +
  theme_minimal()

disagreement_plot

ggsave(
  filename = file.path(project_paths$figures, "tse_ose_method_disagreement_difference.png"),
  plot = disagreement_plot,
  width = 9,
  height = 5,
  dpi = 300
)
