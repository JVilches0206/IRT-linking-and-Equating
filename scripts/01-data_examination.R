# PROJECT: IRT Linking and True-Score Equating
# SCRIPT: 01_data_examination.R
# PURPOSE: Examine and validate assessment response data

# 1. LOAD PROJECT SETUP
source("scripts/00-setup.R")

# 2. LOAD ASSESSMENT DATA
test1 <- read.csv(
  file.path(project_paths$data, "test1.csv"), 
  check.names = FALSE
  )

test2 <- read.csv(
  file.path(project_paths$data, "test2.csv"), 
  check.names = FALSE
  )

# 3. IDENTIFY COMMON AND FORM-SPECIFIC ITEMS
anchor_items <- intersect(names(test1), names(test2))

test1_unique <- setdiff(names(test1), anchor_items)
test2_unique <- setdiff(names(test2), anchor_items)

# 4. EXAMINE ASSESSMENT STRUCTURE
cat("\n--- ASSESSMENT STRUCTURE ---\n")

cat("Test 1 dimensions:", dim(test1), "\n")
cat("Test 2 dimensions:", dim(test2), "\n")

cat("Test 1 respondents:", nrow(test1), "\n")
cat("Test 2 respondents:", nrow(test2), "\n")

cat("Test 1 items:", ncol(test1), "\n")
cat("Test 2 items:", ncol(test2), "\n")

cat("Common items:", length(anchor_items), "\n")
cat("Test 1 unique items:", length(test1_unique), "\n")
cat("Test 2 unique items:", length(test2_unique), "\n")

# 5. VALIDATE RESPONSE DATA
stopifnot(ncol(test1) == 40, ncol(test2) == 40, length(anchor_items) == 12)

stopifnot(
  !anyDuplicated(names(test1)),
  !anyDuplicated(names(test2))
)

stopifnot(
  all(vapply(test1, is.numeric, logical(1))),
  all(vapply(test2, is.numeric, logical(1)))
)

stopifnot(
  !anyNA(test1),
  !anyNA(test2)
)

stopifnot(
  all(unlist(test1) %in% c(0, 1)),
  all(unlist(test2) %in% c(0, 1))
)

cat("\nAll data validation checks passed.\n")

# 6. ITEM-LEVEL DESCRIPTIVE STATISTICS
test1_p <- colMeans(test1)
test2_p <- colMeans(test2)

anchor_comparison <- data.frame(
  Item = anchor_items,
  Test1 = test1_p[anchor_items],
  Test2 = test2_p[anchor_items]
)

print(anchor_comparison)

# Visualize anchor item proportions
anchor_plot <- anchor_comparison %>%
  pivot_longer(
    cols = c(Test1, Test2),
    names_to = "Assessment",
    values_to = "Proportion_Correct"
  ) %>%
  ggplot(
    aes(x = Item, y = Proportion_Correct, fill = Assessment)
  ) +
  geom_col(position = "dodge") +
  labs(
    title = "Anchor Item Proportion Correct",
    subtitle = "Descriptive comparison across assessment populations",
    x = "Anchor Item",
    y = "Proportion Correct",
    fill = "Assessment"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(anchor_plot)

# 7. TOTAL SCORE DESCRIPTIVES
# Calculate scores without modifying the original datasets
test1_total <- rowSums(test1)
test2_total <- rowSums(test2)

score_data <- bind_rows(
  data.frame(
    Assessment = "Test 1",
    Total_Score = test1_total
  ),
  data.frame(
    Assessment = "Test 2",
    Total_Score = test2_total
  )
)

# Descriptive statistics
score_summary <- score_data %>%
  group_by(Assessment) %>%
  summarise(
    N = n(),
    Mean = mean(Total_Score),
    SD = sd(Total_Score),
    Minimum = min(Total_Score),
    Median = median(Total_Score),
    Maximum = max(Total_Score),
    .groups = "drop"
  )

print(score_summary)

# Visualize total score distributions
score_plot <- ggplot(
  score_data,
  aes(x = Total_Score, fill = Assessment)
) +
  geom_histogram(
    position = "identity",
    alpha = 0.5,
    bins = 20
  ) +
  labs(
    title = "Total Score Distributions",
    subtitle = "Descriptive comparison across assessment populations",
    x = "Total Raw Score",
    y = "Frequency"
  ) +
  theme_minimal()

print(score_plot)

# 8. SAVE RESULTS
examination_results <- list(
  test1 = test1,
  test2 = test2,
  anchor_items = anchor_items,
  test1_unique = test1_unique,
  test2_unique = test2_unique,
  item_proportions = list(
    Test1 = test1_p,
    Test2 = test2_p
  ),
  anchor_comparison = anchor_comparison,
  score_data = score_data,
  score_summary = score_summary
)

saveRDS(
  examination_results,
  file = file.path(
    project_paths$output_data,
    "data_examination_results.rds"
  )
)

cat("\nData examination complete.\n")
cat("Results saved to outputs/data/data_examination_results.rds\n")
