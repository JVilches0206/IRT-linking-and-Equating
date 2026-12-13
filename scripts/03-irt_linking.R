# 03 - IRT LINKING
############################################################
# Script 03: IRT Linking
#
# Purpose:
# Estimate transformations that place Test 2 (Revised)
# onto the reference scale of Test 1 (Original).
#
# Linking methods:
# 1. Mean-Mean
# 2. Mean-Sigma
# 3. Haebara
# 4. Stocking-Lord
############################################################

# 1. Load project setup ------------------------------------

source("scripts/00-setup.R")

# 2. Load calibration results ------------------------------

calibration_results <- readRDS(
  file.path(project_paths$calibration, "calibration_results.rds")
)


# 3. Retrieve calibrated models ----------------------------

model_test1 <- calibration_results$models$test1
model_test2 <- calibration_results$models$test2

# 4. Identify common anchor items --------------------------

items_test1 <- rownames(
  coef(model_test1, IRTpars = TRUE, simplify = TRUE)$items
)

items_test2 <- rownames(
  coef(model_test2, IRTpars = TRUE, simplify = TRUE)$items
)

anchor_items <- intersect(items_test1, items_test2)


# 5. Validate models and anchor items ----------------------

expected_anchors <- c(
  "S4", "S7", "S11", "S15", "S16", "S18",
  "S19", "S24", "S27", "S28", "S35", "S37"
)

stopifnot(length(items_test1) == 40)
stopifnot(length(items_test2) == 40)
stopifnot(length(anchor_items) == 12)

stopifnot(setequal(anchor_items, expected_anchors))


# 6. Display validation results ----------------------------

cat("\nIRT linking preparation completed.\n")

cat("\nTest 1 items:", length(items_test1))
cat("\nTest 2 items:", length(items_test2))
cat("\nCommon anchor items:", length(anchor_items), "\n")

print(anchor_items)

# 7. Prepare models for equateIRT ---------------------------
model_list <- list(Test1 = model_test1, Test2 = model_test2)
# mirt() estimated the item parameters independently for each assessment. However, the equateIRT package 
# needs those estimates organized into a format it can use for linking

linked_models <- modIRT(est.mods = model_list, names = c("Test1", "Test2"), display = FALSE)
# modIRT() converts the fitted models into an object that equateIRT package can use for linking procedures.

cat("\nModels successfully prepared for equating.\n")

# These names identify the assessments within the linking object. 
# We'll use them to specify which assessment is being transformed and which serves as the reference.
# Our intended direction is: \[\text{Test 2} \longrightarrow \text{Test 1}\]
# The original assessment establishes the reference scale.

# 8. Estimate linking transformations ----------------------
linking_methods <- c("mean-mean", "mean-sigma", "Haebara", "Stocking-Lord")
linking_results <- list()

for (method in linking_methods) {
  
  linking_results[[method]] <- direc(
    mods = linked_models,
    which = c("Test2", "Test1"),
    method = method,
    D = 1,
    quadrature = TRUE,
    nq = 30
  )
  
}
# The direc() function is the function that estimates the linking transformation
# mods = the prepared calibration models
# which specifies the direction of linking. 
# method = the specific linking method
# D = 1, the logistic scaling constant consistent with MIRT parameterization.
# Quadrature = TRUE = numerical quadrature the the response-function-based methods
# n1 = 30 = 30 quadrature points

cat("\nLinking transformations estimated.\n")

# 9. Extract linking coefficients --------------------------

linking_coefficients <- bind_rows(
  lapply(names(linking_results), function(method) {
    
    coefficients <- eqc(linking_results[[method]])
    data.frame(Method = method, 
               A = coefficients[1, "A"], 
               B = coefficients[1, "B"])
  })
)

print(linking_coefficients)

# 10. Extract linked item parameters -----------------------

linked_parameters <- bind_rows(
  lapply(names(linking_results), function(method) {
    
    item_parameters <- itm(linking_results[[method]])
    item_parameters$Method <- method
    item_parameters
    
  })
)

print(head(linked_parameters))

unique(linked_parameters$Item)

# 10. Organize linked item parameters ----------------------

linked_parameters_clean <- linked_parameters %>%
  mutate(
    Parameter = case_when(
      grepl("^Dffclt", Item) ~ "Difficulty",
      grepl("^Dscrmn", Item) ~ "Discrimination"
    ),
    Item = sub("^[^.]+\\.", "", Item)
  ) %>%
  select(
    Method,
    Item,
    Parameter,
    Test2,
    Test1,
    Test2.as.Test1
  ) %>%
  arrange(Method, Item, Parameter)

print(head(linked_parameters_clean, 12))

# 11. Validate linked parameter estimates ------------------

linked_parameter_check <- linked_parameters_clean %>%
  group_by(Method, Parameter) %>%
  summarise(
    Total_Items = n(),
    Available_Test2 = sum(!is.na(Test2)),
    Available_Linked = sum(!is.na(Test2.as.Test1)),
    .groups = "drop"
  )

print(linked_parameter_check)

# 12. Save linking results ----------------------------------

linking_analysis <- list(
  linking_results = linking_results,
  linking_coefficients = linking_coefficients,
  linked_parameters = linked_parameters_clean,
  linked_parameter_check = linked_parameter_check,
  anchor_items = anchor_items
)

saveRDS(
  linking_analysis,
  file.path(
    project_paths$linking,
    "linking_results.rds"
  )
)

cat("\nLinking results successfully saved.\n")
