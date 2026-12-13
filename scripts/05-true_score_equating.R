# 05-true_score_equating.R
# True-Score Equating

# 1. Setup ----------------------------------------------------

source("scripts/00-setup.R")

# Load TCC evaluation results
tcc_evaluation_results <- readRDS(
  file.path(project_paths$evaluation, "tcc_evaluation_results.rds")
)

# Retrieve TCC objects
original_tcc <- tcc_evaluation_results$original_tcc

linked_tcc_all <- tcc_evaluation_results$linked_tcc

tcc_comparison <- tcc_evaluation_results$tcc_comparison

# Verify loaded objects
print(names(tcc_evaluation_results))
print(dim(original_tcc))
print(dim(linked_tcc_all))

# 2. Check true-score coverage -------------------------------

original_tcc %>% summarise(Minimum_Score = min(Original_TCC), Maximum_Score = max(Original_TCC))

linked_tcc_all %>% group_by(Method) %>%
  summarise(Minimum_Score = min(TCC), 
            Maximum_Score = max(TCC), 
            .groups = "drop")

# 4. Define common true-score range --------------------------

common_minimum <- max(
  min(original_tcc$Original_TCC),
  linked_tcc_all %>% 
    group_by(Method) %>%
    summarise(Minimum = min(TCC)) %>%
    pull(Minimum)
)

common_maximum <- min(
  max(original_tcc$Original_TCC),
  linked_tcc_all %>%
    group_by(Method) %>%
    summarise(Maximum = max(TCC)) %>%
    pull(Maximum)
)

supported_true_scores <- ceiling(common_minimum):floor(common_maximum)

print(common_minimum)
print(common_maximum)
print(supported_true_scores)

# 5. True-score equating for all linking methods-----------------

true_score_equating <- linked_tcc_all %>%
  group_by(Method) %>%
  group_modify(~ {
    
    # Isolate the current method's revised-form TCC
    method_curve <- .x %>% arrange(Theta)
    
    # Convert revised-form true scores to original-form equivalents
    data.frame(Revised_True_Score = supported_true_scores) %>%
      mutate(
        Theta = approx(x = method_curve$TCC, y = method_curve$Theta,
                       xout = Revised_True_Score, rule = 1)$y,
        
        Original_True_Score = approx(x = original_tcc$Theta, y = original_tcc$Original_TCC,
                                     xout = Theta, rule = 1)$y
      ) %>%
      mutate(Score_Difference = Original_True_Score - Revised_True_Score)
    
  }) %>%
  ungroup()

true_score_equating

# Inspect conversion tables
true_score_equating %>% group_by(Method) %>% slice_head(n = 6)

# Check conversion completeness
true_score_equating %>%
  group_by(Method) %>%
  summarise(Missing_Conversions = sum(is.na(Original_True_Score)),
            Complete = all(!is.na(Original_True_Score)),
            Monotonic = all(diff(Original_True_Score) > 0),
            .groups = "drop")

true_score_equating %>%
  group_by(Method) %>%
  summarise(Mean_Difference = mean(Score_Difference), SD_Difference = sd(Score_Difference),
            Minimum_Difference = min(Score_Difference), Maximum_Difference = max(Score_Difference),
            .groups = "drop")

true_score_equating %>%
  select(Method, Revised_True_Score, Original_True_Score) %>%
  tidyr::pivot_wider(names_from = Method, values_from = Original_True_Score) %>%
  print(n = Inf)


saveRDS(true_score_equating, file.path(project_paths$equating, "true_score_equating.rds"))
