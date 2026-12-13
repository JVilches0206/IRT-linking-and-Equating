# 06-observed_score_equating.R
# IRT Observed-Score Equating

# 1. Setup
source("scripts/00-setup.R")

# 2. Load calibration results
calibration_results <- readRDS(file.path(project_paths$calibration, "calibration_results.rds"))

# 3. Load linking results
linking_analysis <- readRDS(file.path(project_paths$linking, "linking_results.rds"))

linking_results <- linking_analysis$linking_results

# 4. Identify linking methods
linking_methods <- names(linking_results)

print(linking_methods)

# 5. Verify linking direction
lapply(linking_results, 
       function(x) {
         list(Method = x$method, Forms = x$forms, A = x$A, B = x$B)
         })
# Test2.Test1 means that Test 2 is being transformed onto Test 1's reference scale.

# 6. Extract Test 1 reference model
model_test1 <- calibration_results$models$test1

# 7. Estimate Test 1 ability distribution
theta_test1 <- fscores(model_test1, method = "EAP")

# 8. Examine reference ability distribution
summary(theta_test1)
sd(theta_test1)
mean(theta_test1)

hist(theta_test1, breaks = 20, 
     main = "Test 1 Reference Ability Distribution",
     xlab = "Estimated Ability (Theta; Estimated via EAP)"
)

# 9. Construct empirical reference distribution
reference_theta <- as.numeric(theta_test1)

reference_weights <- rep(1 / length(reference_theta), length(reference_theta))

# 10. Validate reference distribution
length(reference_theta)
length(reference_weights)

sum(reference_weights)
summary(reference_weights)

# 11. Prepare models for equateIRT
model_list <- list(
  Test1 = calibration_results$models$test1,
  Test2 = calibration_results$models$test2
)

linked_models_ose <- equateIRT::modIRT(
  est.mods = model_list,
  names = c("Test1", "Test2"),
  display = FALSE
)

# 12. Estimate reverse-direction linking coefficients
ose_linking_results <- list()

for (method in linking_methods) {
  
  ose_linking_results[[method]] <- equateIRT::direc(
    mods = linked_models_ose,
    which = c("Test1", "Test2"),
    method = method,
    D = 1,
    quadrature = TRUE,
    nq = 30
  )
}

# 13. Verify direction and coefficients
lapply(ose_linking_results, function(x) {
  list(
    Method = x$method,
    Forms = x$forms,
    A = x$A,
    B = x$B
  )
})

# 14. Perform observed-score equating
ose_results <- list()

for (method in linking_methods) {
  
  ose_results[[method]] <- equateIRT::score(
    obj = ose_linking_results[[method]],
    method = "OSE",
    scores = 0:40,
    se = TRUE,
    theta = reference_theta,
    weights = reference_weights,
    w = 1,
    anchor.type = "internal"
  )
}

# 15. Inspect observed-score equating output

cbind.data.frame(
SL = psych::headTail(ose_results$`Stocking-Lord`),
H = psych::headTail(ose_results$Haebara),
MS = psych::headTail(ose_results$`mean-sigma`),
MM = psych::headTail(ose_results$`mean-mean`)
)

# 16. Combine observed-score equating results

ose_comparison <- data.frame(
  Test2 = ose_results$Haebara$Test2, # We could've used any output. Test 2 is is just 0 through 40
  Mean_Mean = ose_results$`mean-mean`$Test1.as.Test2,
  Mean_Sigma = ose_results$`mean-sigma`$Test1.as.Test2,
  Haebara = ose_results$Haebara$Test1.as.Test2,
  Stocking_Lord = ose_results$`Stocking-Lord`$Test1.as.Test2
)

psych::headTail(ose_comparison, top = 5, bottom = 5)
# 17. Quantify disagreement among linking methods

ose_comparison$Method_Range <- apply(ose_comparison[, c("Mean_Mean", "Mean_Sigma", "Haebara", "Stocking_Lord")], 1, function(x) max(x) - min(x))

ose_comparison$Method_SD <- apply(ose_comparison[, c("Mean_Mean", "Mean_Sigma", "Haebara", "Stocking_Lord")], 1, sd)

# Summarize disagreement across the score scale
summary(ose_comparison$Method_Range)
summary(ose_comparison$Method_SD)

# Identify scores with the greatest disagreement
ose_comparison[order(-ose_comparison$Method_Range), c("Test2", "Mean_Mean", "Mean_Sigma", "Haebara", "Stocking_Lord", "Method_Range", "Method_SD")] |> head(10)

# 18. Plot observed-score equating functions

ose_long <- ose_comparison |>
  dplyr::select(Test2, Mean_Mean, Mean_Sigma, Haebara, Stocking_Lord) |>
  tidyr::pivot_longer(cols = -Test2, names_to = "Method", values_to = "Equivalent_Test1")

ose_long$Method <- dplyr::recode(ose_long$Method,
                                 Mean_Mean = "Mean-Mean",
                                 Mean_Sigma = "Mean-Sigma",
                                 Stocking_Lord = "Stocking-Lord")

ose_plot <- ggplot2::ggplot(ose_long, ggplot2::aes(x = Test2, y = Equivalent_Test1, color = Method)) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray50") +
  ggplot2::labs(title = "Observed-Score Equating Functions",
                subtitle = "Test 2 observed scores converted to equivalent Test 1 scores",
                x = "Test 2 Observed Score", y = "Equivalent Test 1 Score", color = "Linking Method") +
  ggplot2::theme_minimal()

ose_plot

# 20. Faceted observed-score equating functions

ose_facet_plot <- ggplot2::ggplot(ose_long, aes(x = Test2, y = Equivalent_Test1)) +
  ggplot2::geom_line(linewidth = 1, color = "steelblue4") +
  ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray50") +
  ggplot2::facet_wrap(~ Method, ncol = 2, scales = "fixed") +
  ggplot2::labs(
    title = "Observed-Score Equating Functions by Linking Method",
    subtitle = "Test 2 observed scores converted to equivalent Test 1 scores",
    x = "Test 2 Observed Score",
    y = "Equivalent Test 1 Score"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(strip.text = ggplot2::element_text(face = "bold", size = 11),
                 plot.title = ggplot2::element_text(face = "bold"))

ose_facet_plot


# 21. Save observed-score equating figures

# Combined figure
ggplot2::ggsave(filename = file.path(project_paths$figures, "observed_score_equating_functions.png"),
  plot = ose_plot, width = 9, height = 6, dpi = 300)

# Faceted figure
ggplot2::ggsave(filename = file.path(project_paths$figures, "observed_score_equating_facets.png"),
  plot = ose_facet_plot, width = 10, height = 8, dpi = 300)

# 22. Save observed-score equating results

ose_analysis <- list(
  # Equating results
  ose_results = ose_results,
  
  # Comparison across linking methods
  ose_comparison = ose_comparison,
  
  # Long-format data for plotting
  ose_long = ose_long,
  
  # Linking coefficients
  linking_results = ose_linking_results,
  
  # Reference population information
  reference_distribution = list(theta = reference_theta,
                                weights = reference_weights,
                                population = "Test1",
                                estimation_method = "EAP"),
  
  # Analysis specifications
  specifications = list(equating_method = "Observed-score equating",
                        score_direction = "Test2 to Test1",
                        score_range = 0:40,
                        anchor_type = "internal",
                        synthetic_weight = 1,
                        standard_errors = TRUE)
)

# Save results
saveRDS(ose_analysis,
  file = file.path(project_paths$equating, "observed_score_equating_results.rds")
)

file.exists(file.path(project_paths$equating, "observed_score_equating_results.rds"))

