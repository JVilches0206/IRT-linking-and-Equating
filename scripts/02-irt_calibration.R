############################################################
# PROJECT: IRT Linking and True-Score Equating
# SCRIPT: 02_irt_calibration.R
# PURPOSE: Independently calibrate both assessment forms
#          using a unidimensional 2PL IRT model.
############################################################

# 1. LOAD PROJECT SETUP AND EXAMINED DATA

source("scripts/00-setup.R")

examination_results <- readRDS(
  file.path(
    project_paths$output_data,
    "data_examination_results.rds"
  )
)

test1 <- examination_results$test1
test2 <- examination_results$test2
anchor_items <- examination_results$anchor_items

cat("Assessment data loaded from Script 01.\n")

# Verify expected anchor item identities
expected_anchor_items <- c(
  "S4", "S7", "S11", "S15", "S16", "S18",
  "S19", "S24", "S27", "S28", "S35", "S37"
)

stopifnot(setequal(anchor_items, expected_anchor_items))

# 2. INDEPENDENT 2PL CALIBRATION

# Calibrate original assessment
model_test1 <- mirt(
  data = test1,
  model = 1,
  itemtype = "2PL",
  SE = TRUE,
  verbose = FALSE
)

# Calibrate revised assessment
model_test2 <- mirt(
  data = test2,
  model = 1,
  itemtype = "2PL",
  SE = TRUE,
  verbose = FALSE
)

cat("Independent 2PL calibration completed.\n")

# Extract item parameter estimates
params_test1 <- coef(
  model_test1,
  IRTpars = TRUE,
  simplify = TRUE
)$items

params_test2 <- coef(
  model_test2,
  IRTpars = TRUE,
  simplify = TRUE
)$items

# Verify parameter extraction
stopifnot(
  all(c("a", "b") %in% colnames(params_test1)),
  all(c("a", "b") %in% colnames(params_test2))
)

# 3. MODEL CONVERGENCE
## The estimation algorithm tries to find parameter values that maximize the likelihood of observing the response
## data under the specified IRT model. Convergence tells us whether the numerical estimation successfully reached
## its stopping criteria. 

converged_test1 <- extract.mirt(model_test1, "converged")
converged_test2 <- extract.mirt(model_test2, "converged")

convergence_summary <- tibble(
  Assessment = c("Test 1: Original", "Test 2: Revised"),
  Converged = c(converged_test1, converged_test2)
)

print(convergence_summary)

# parameters from a model that didn't converge are not reliable. 

# 4. GLOBAL MODEL FIT
## M2 is the M2 limited information goodness of fit statistic 
fit_test1 <- M2(model_test1)
fit_test2 <- M2(model_test2)

## The M2 statistic evaluates discrepancies between observed and model implied response information, 
## particularly item-response proportions. Stated differently:
## Does the overall response structure predicted by the IRT model resemble the observed response restructure

global_fit_summary <- bind_rows(
  as.data.frame(fit_test1) %>% mutate(Assessment = "Test 1: Original"),
  as.data.frame(fit_test2) %>% mutate(Assessment = "Test 2: Revised")
) %>% relocate(Assessment)

print(global_fit_summary)
# Looking at the p-value, we want p > .05, p > .05 means we do not have evidence to reject model fit. 
# if p < .05, this means we have evidence that the model does not adequately reproduce the observed response pattern.

# 5. ITEM-LEVEL MODEL FIT
## M2 examines overall model fit while item-fit analysis examines whether individual items behave as the model predicts.

item_fit_test1 <- itemfit(model_test1)
item_fit_test2 <- itemfit(model_test2)

# Verify expected item-fit statistic
stopifnot("p.S_X2" %in% names(item_fit_test1), "p.S_X2" %in% names(item_fit_test2))

# The S-X^2 item fit statistic compares observed item-response behavior with the response behavior expected under the 
# FITTED irt model, using groups formed according to respondents' estimated ability. Essentially:
## "Does this particular item behave as the 2PL model predicts across different levels of estimated ability?"
## Imagine an item that the model predicts should have a particular probability of being answered correctly by respondents at different ability levels.
## If observed response patterns differ substantially from those predictions, the item may be flagged for misfit.

# Apply Benjamini-Hochberg adjustment
# BH is a method for adjusting p-values. We do this because if we conduct 40 separate item-fit tests, the probability
# of obtaining at least one statistically significant result be chance increases 
item_fit_test1 <- item_fit_test1 %>%
  mutate(
    adjusted_p = p.adjust(p.S_X2, method = "BH"),
    Assessment = "Test 1: Original"
  )

item_fit_test2 <- item_fit_test2 %>%
  mutate(
    adjusted_p = p.adjust(p.S_X2, method = "BH"),
    Assessment = "Test 2: Revised"
  )

# Consolidate item-fit results
item_fit_all <- bind_rows(item_fit_test1, item_fit_test2)

# Identify items flagged by the adjusted diagnostic
misfit_items <- item_fit_all %>% filter(!is.na(adjusted_p), adjusted_p < .05)

# Summarize item-fit results
item_fit_summary <- item_fit_all %>%
  group_by(Assessment) %>%
  summarise(Items_Examined = n(), Items_Flagged = sum(adjusted_p < .05, na.rm = TRUE),
            .groups = "drop")

print(item_fit_summary)
# BH controls the false discovery rate rather than the familywise error rate. The threshold is 'adjusted_p < .05'
# An item meeting this criterion is flagged. It must be stated that an item not flagged is necessarily a perfect item.
# It simply means that the item wasn't identified as  significant under this specific diagnostic and adjustment protocol

# 6. LOCAL DEPENDENCE: YEN'S Q3
# Local independence is an underlying assumption of standard unidimensional IRT models.
# Mathematically, once we condition on a respondent's ability, their responses to different items should be statistically independent.
# In other words, performance on one item should not influence performance on another item.

# Extract residual correlation matrices
residual_test1 <- residuals(model_test1, type = "Q3")
residual_test2 <- residuals(model_test2, type = "Q3")

# Suppose two items ask essentially the same question using slightly different wording.
# After accounting for ability, one who answers one item correctly may be unusually likely to another item correctly.
# Yen's Q3 examines residual correlations between item pairs after accounting for the fitted latent trait.

# Summarize off-diagonal residual correlations
summarize_residuals <- function(x, assessment) {
  
  residual_values <- x[upper.tri(x)]
  
  tibble(
    Assessment = assessment,
    Mean_Absolute_Q3 = mean(abs(residual_values), na.rm = TRUE),
    Median_Absolute_Q3 = median(abs(residual_values), na.rm = TRUE),
    Maximum_Absolute_Q3 = max(abs(residual_values), na.rm = TRUE),
    N_Item_Pairs = sum(!is.na(residual_values))
  )
}

residual_summary <- bind_rows(
  summarize_residuals(residual_test1, "Test 1: Original"),
  summarize_residuals(residual_test2, "Test 2: Revised")
)

print(residual_summary)

# Q3 pattern	Possible interpretation
# Near zero	  Little residual association
# Positive	  Respondents' responses to the item pair are more similar than expected
# Negative	  Respondents' responses are less similar than expected

# 7. UNLINKED ANCHOR PARAMETER ESTIMATES

# Extract independently calibrated anchor parameters.
anchor_params <- tibble(
  Item = anchor_items,
  
  a_test1 = params_test1[anchor_items, "a"],
  a_test2 = params_test2[anchor_items, "a"],
  
  b_test1 = params_test1[anchor_items, "b"],
  b_test2 = params_test2[anchor_items, "b"]
)

print(anchor_params)
# IMPORTANT:
# These parameter estimates come from separate latent scales.
# Raw differences cannot be interpreted as anchor drift or DIF.
# Common-scale comparisons will be examined after linking.

# We have 12 common items, but the two assessments were administered to different populations.
# The independently calibrated forms have different latent scales.
# Thus, we cannot simply compare the estimated parameters and conclude that an anchor item has changed.

# b_1 = -1.69, and b_2 = -2.08. 
# The difference between the two doesn't that item S15 suddenly became easier.
# This could reflect differences in the latent scales resulting from independent calibration.
# This is why we perform linking. After linking, one can compare the anchor parameters on a common scale.

# 8. CONSOLIDATE CALIBRATION RESULTS

calibration_results <- list(
  
  models = list(test1 = model_test1, test2 = model_test2),
  
  parameters = list(test1 = params_test1, test2 = params_test2),
  
  convergence = convergence_summary,
  
  global_fit = global_fit_summary,
  
  item_fit = list(test1 = item_fit_test1, test2 = item_fit_test2,
                  combined = item_fit_all, flagged = misfit_items,
                  summary = item_fit_summary),
  
  residuals = list(test1 = residual_test1, test2 = residual_test2, summary = residual_summary),
  
  anchors = list(items = anchor_items, parameters = anchor_params)
)

# 9. SAVE CALIBRATION RESULTS

saveRDS(
  calibration_results,
  file = file.path(
    project_paths$calibration,
    "calibration_results.rds"
  )
)

# 10. COMPLETION SUMMARY

cat("\n============================================\n")
cat("IRT CALIBRATION COMPLETE\n")
cat("============================================\n")
cat("Test 1 converged:", converged_test1, "\n")
cat("Test 2 converged:", converged_test2, "\n")
cat("Calibration results saved successfully.\n")
cat("============================================\n")

