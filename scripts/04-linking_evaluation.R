# Script 04: Linking Evaluation

# Purpose:
# Evaluate the results of four IRT linking methods:
# Mean-Mean, Mean-Sigma, Haebara, and Stocking-Lord.

# Evaluation includes:
# 1. Transformation coefficient comparisons
# 2. Linked item parameter comparisons
# 3. Test characteristic curve comparisons
# 4. Differences in expected test scores

# 1. Load project setup ------------------------------------

source("scripts/00-setup.R")

# 2. Load linking results ----------------------------------

linking_analysis <- readRDS(
  file.path(project_paths$linking, "linking_results.rds")
)

# 3. Retrieve linking outputs ------------------------------

linking_coefficients <- linking_analysis$linking_coefficients
linked_parameters <- linking_analysis$linked_parameters
linking_results <- linking_analysis$linking_results
anchor_items <- linking_analysis$anchor_items


# 4. Display initial information --------------------------

cat("\nLinking evaluation preparation completed.\n")

cat("\nLinking methods:\n")
print(linking_coefficients$Method)

cat("\nNumber of anchor items:", length(anchor_items), "\n")

cat("\nLinked parameter table dimensions:\n")
print(dim(linked_parameters))

# 5. Compare transformation coefficients ------------------
# theta_1 = A*theta_2 + B. We are transforming test 2 latent scores to latent test 1 scores.
# A (Slope) = controls the change in the latent scale's unit of measurement
# B (intercept) = controls the shift in origin.
# If two methods produce similar A and B estimates, they are applying similar transformations. 
# Differences in either coefficient can affect the placement of revised-form items on the original scale.

linking_coefficient_summary <- linking_coefficients %>%
  mutate(A_difference = A - mean(A),
         B_difference = B - mean(B)
         ) %>% 
  arrange(Method)

print(linking_coefficient_summary)
# For each method we are calculating the deviation from the average coefficient across the four methods.
# THIS IS NOT A STATISTICAL TEST. The average is simply a reference point for seeing how much the methods differ.

# 6. Visualize transformation coefficients -----------------

coefficient_plot <- ggplot(linking_coefficients, aes(x = Method, y = A)) +
  geom_col() +
  labs(title = "Comparison of Linking Slope Coefficients", x = "Linking Method", y = "Slope Coefficient (A)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

print(coefficient_plot)

# 7. Compare linked item difficulty parameters -------------

difficulty_comparison <- linked_parameters %>%
  filter(Parameter == "Difficulty") %>%
  filter(!is.na(Test2.as.Test1)) %>%
  select(Method, Item, Test2.as.Test1) %>%
  pivot_wider(names_from = Method, values_from = Test2.as.Test1)

print(head(difficulty_comparison))

# 8. Quantify differences in linked item difficulties -------

difficulty_matrix <- difficulty_comparison %>% select(-Item) %>% as.matrix()

difficulty_method_differences <- as.data.frame(
  as.matrix(
    dist(t(difficulty_matrix))
  )
)

rownames(difficulty_method_differences) <- colnames(difficulty_matrix)
colnames(difficulty_method_differences) <- colnames(difficulty_matrix)

print(round(difficulty_method_differences, 4))

# 9. Calculate pairwise difficulty differences -------------

method_pairs <- combn(colnames(difficulty_matrix), 2, simplify = FALSE)

difficulty_difference_summary <- purrr::map_dfr(method_pairs,
  function(pair) {
    
    differences <- difficulty_comparison[[pair[1]]] - difficulty_comparison[[pair[2]]]
    
    data.frame(
      Method_1 = pair[1], Method_2 = pair[2], N_Items = length(differences),
      MAD = mean(abs(differences)), RMSD = sqrt(mean(differences^2)),
      Maximum_Difference = max(abs(differences))
    )
  }
)

print(difficulty_difference_summary)

# 10. Compare linked item discrimination parameters ----------

discrimination_comparison <- linked_parameters %>%
  filter(Parameter == "Discrimination") %>%
  filter(!is.na(Test2.as.Test1)) %>%
  select(Method, Item, Test2.as.Test1) %>%
  pivot_wider(names_from = Method, values_from = Test2.as.Test1)

print(head(discrimination_comparison))

# 11. Quantify differences in linked item discrimination ----

discrimination_matrix <- discrimination_comparison %>% select(-Item) %>% as.matrix()

discrimination_method_differences <- as.data.frame(
  as.matrix(
    dist(t(discrimination_matrix))
  )
)

rownames(discrimination_method_differences) <- colnames(discrimination_matrix)
colnames(discrimination_method_differences) <- colnames(discrimination_matrix)

print(round(discrimination_method_differences, 4))

# 12. Calculate pairwise discrimination differences --------

discrimination_difference_summary <- purrr::map_dfr(method_pairs, 
                                                    function(pair) {
differences <- discrimination_comparison[[pair[1]]] - discrimination_comparison[[pair[2]]]
    
    data.frame(Method_1 = pair[1], Method_2 = pair[2], N_Items = length(differences),
               MAD = mean(abs(differences)), RMSD = sqrt(mean(differences^2)),
               Maximum_Difference = max(abs(differences))
    )
  }
)

print(discrimination_difference_summary)

# 13. Prepare latent ability grid --------------------------

theta_grid <- seq(from = -4, to = 4, by = 0.01)

cat("\nLatent ability grid prepared.\n")
cat("Minimum theta:", min(theta_grid), "\n")
cat("Maximum theta:", max(theta_grid), "\n")
cat("Number of theta values:", length(theta_grid), "\n")

# 14. Retrieve original-form item parameters ----------------

calibration_results <- readRDS(
  file.path(project_paths$calibration, "calibration_results.rds")
)

original_parameters <- coef(
  calibration_results$models$test1,
  IRTpars = TRUE,
  simplify = TRUE
)$items %>%
  as.data.frame() %>%
  tibble::rownames_to_column("Item") %>%
  select(Item, a, b)


print(head(original_parameters))
print(dim(original_parameters))

# 15. Calculate original-form TCC ----------------------------
# For the 2PL model, the probability of a correct response to item i at ability theta is:
# P_i(theta) = 1 / 1 + exp[-a_i(theta - b_i)]

# Test Characteristic Curve (TCC) sums those probabilities across all 40 items:
# T(theta) = SUM(P_i(theta))

original_tcc <- sapply(
  theta_grid,
  function(theta) {
    probabilities <- 1 / (1 + exp(-original_parameters$a * (theta - original_parameters$b)))
    sum(probabilities)
  }
)

original_tcc <- data.frame(Theta = theta_grid, Original_TCC = original_tcc)

print(head(original_tcc))
print(tail(original_tcc))
psych::headTail(original_tcc)

calculate_linked_tcc <- function(method) {
  
  method_parameters <- linked_parameters %>%
    filter(Method == method, !is.na(Test2.as.Test1)) %>%
    select(Item, Parameter, Test2.as.Test1) %>%
    tidyr::pivot_wider(names_from = Parameter, values_from = Test2.as.Test1) %>%
    rename(a = Discrimination, b = Difficulty) %>%
    arrange(Item)
  
  tcc <- sapply(theta_grid, function(theta) {
      probabilities <- 1 / (1 + exp(-method_parameters$a * (theta - method_parameters$b)))
      sum(probabilities)
    }
  )
  
  data.frame(Theta = theta_grid, TCC = tcc, Method = method)
}

# Calculate TCCs for all four linking methods

linked_tcc_all <- purrr::map_dfr(
  c("mean-mean", "mean-sigma", "Haebara", "Stocking-Lord"),
  calculate_linked_tcc
)

print(head(linked_tcc_all))
print(
  linked_tcc_all %>% 
    group_by(Method) %>%
    summarise(Minimum_TCC = min(TCC), Maximum_TCC = max(TCC), .groups = "drop")
)

print(dim(linked_tcc_all))

tcc_comparison <- original_tcc %>%
  rename(TCC = Original_TCC) %>%
  mutate(Method = "Original Test 1") %>%
  bind_rows(linked_tcc_all) %>%
  arrange(Method, Theta)

print(head(tcc_comparison))
print(dim(tcc_comparison))

# 18. Plot test characteristic curves ------------------------

ggplot(tcc_comparison,
  aes(x = Theta, y = TCC, color = Method, linetype = Method)
  ) +
  geom_line(linewidth = 1) +
  labs(title = "Test Characteristic Curves by Linking Method",
       subtitle = "Original form and linked revised form",
       x = expression(theta), 
       y = "Expected Total Score",
       color = "Form / Method",
       linetype = "Form / Method") +
  theme_minimal() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

# 19. Quantify TCC differences -------------------------------

tcc_differences <- linked_tcc_all %>%
  left_join(original_tcc, by = "Theta") %>%
  mutate(Difference = TCC - Original_TCC,
         Absolute_Difference = abs(Difference),
         Squared_Difference = Difference^2)

tcc_difference_summary <- tcc_differences %>%
  group_by(Method) %>%
  summarise(Mean_Difference = mean(Difference), 
            Mean_Absolute_Difference = mean(Absolute_Difference),
            RMSD = sqrt(mean(Squared_Difference)),
            Maximum_Absolute_Difference = max(Absolute_Difference),
            Minimum_Difference = min(Difference),
            Maximum_Difference = max(Difference),
            .groups = "drop")

print(tcc_difference_summary)

# 20. Plot TCC differences across ability --------------------

ggplot(tcc_differences, aes(x = Theta, y = Difference, color = Method)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Differences Between Linked and Original TCCs",
       subtitle = "Revised-form expected score minus original-form expected score",
       x = expression(theta),
       y = "Expected Score Difference",
       color = "Linking Method") +
  theme_minimal() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

tcc_difference_locations <- tcc_differences %>%
  group_by(Method) %>%
  summarise(Minimum_Difference = min(Difference),
            Theta_at_Minimum = Theta[which.min(Difference)],
            Maximum_Difference = max(Difference),
            Theta_at_Maximum = Theta[which.max(Difference)],
            .groups = "drop")

print(tcc_difference_locations)

# 22. Save TCC evaluation results ----------------------------

tcc_evaluation_results <- list(original_tcc = original_tcc,
                               linked_tcc = linked_tcc_all,
                               tcc_comparison = tcc_comparison,
                               tcc_differences = tcc_differences,
                               difference_summary = tcc_difference_summary,
                               difference_locations = tcc_difference_locations)

saveRDS(tcc_evaluation_results, file.path(project_paths$evaluation, "tcc_evaluation_results.rds"))

cat("TCC evaluation results saved successfully.\n")
