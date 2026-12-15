# Linking and Equating Revised Assessment Forms: An IRT Approach to Score Comparability

**Author:** Joseph R. Vilches, Ph.D.

## Project Overview

This project examines score comparability between an original and a revised assessment form using item response theory (IRT) linking and equating methods. The analysis evaluates how alternative linking procedures influence the transformation of independently calibrated assessment forms and the resulting score conversions.

Using a non-equivalent groups with anchor test (NEAT) design, both forms were independently calibrated using the two-parameter logistic (2PL) model. Twelve common items served as anchors for linking the forms, with Test 1 designated as the reference scale and Test 2 transformed onto that metric.

Four linking methods were examined:

- Mean–Mean
- Mean–Sigma
- Haebara
- Stocking–Lord

The resulting transformations were evaluated through item parameter comparisons, test characteristic curves (TCCs), true-score equating (TSE), and observed-score equating (OSE).

## Key Findings

- Mean–Mean, Haebara, and Stocking–Lord produced broadly similar linking results.
- Mean–Sigma showed greater divergence in portions of the ability and score ranges.
- Agreement among linking methods did not establish equivalence between the original and revised forms. The linked test characteristic curves remained distinct.
- True-score and observed-score equating provided complementary perspectives on score comparability, with differences in the resulting conversions across portions of the score range.
- The findings indicate that scores from the two forms should not be assumed to be directly interchangeable without appropriate score conversion.

## Data and Assessment Design

The analysis used the two assessment datasets provided in the Chapter 8 equating exercise in *A Course on Test and Item Analyses*, available through Educational Measurement Surveys.

Each form contained:

- 1,000 respondents
- 40 dichotomously scored items
- 12 common anchor items
- 28 form-specific items

The two forms were administered to independent respondent groups. Accordingly, the analysis used a NEAT design to account for the fact that differences between forms and differences between respondent populations may both contribute to observed score differences.

**Note:** The original datasets are not included in this repository. Users interested in reproducing the analysis must obtain the source datasets independently and place them in the project's data directory.

## Analytical Workflow

The project follows a sequential analytical workflow:

1. **Data preparation and examination** — inspect the assessment datasets and identify common and form-specific items.
2. **IRT calibration** — independently calibrate both forms using the 2PL model.
3. **IRT linking** — estimate scale transformations using Mean–Mean, Mean–Sigma, Haebara, and Stocking–Lord.
4. **Linking evaluation** — compare linked item parameters and test characteristic curves.
5. **True-score equating** — estimate corresponding expected scores across forms at equivalent ability levels.
6. **Observed-score equating** — estimate corresponding observed scores using the Test 1 ability distribution as the reference population.
7. **Comparative evaluation** — examine agreement and differences between linking methods and between true-score and observed-score equating.

## Repository Structure

```text
IRT-linking-and-Equating/
│
├── scripts/
│   ├── 00-setup.R
│   ├── 01-data_examination.R
│   ├── 02-irt_calibration.R
│   ├── 03-irt_linking.R
│   ├── 04-linking_evaluation.R
│   ├── 05-true_score_equating.R
│   ├── 06-observed_score_equating.R
│   └── 07-TSE_vs_OSE.R
│
├── figures/
│   ├── observed_score_equating_functions.png
│   ├── observed_score_equating_facets.png
│   └── tse_ose_method_disagreement_difference.png
│
└── report/
    ├── Consulting_Report.Rmd
    └── Consulting_Report.html
```

## Methods and Technical Details

### 2PL Calibration

Both assessment forms were independently calibrated using the two-parameter logistic model. Item discrimination and difficulty estimates were obtained for each form before linking.

### Linking

The four linking methods estimate the linear transformation:

$\theta_1^* = A\theta_2 + B$

where Test 1 provides the reference scale and Test 2 is transformed onto that scale.

Mean–Mean and Mean–Sigma use summary statistics of common-item parameter estimates. Haebara and Stocking–Lord use response-function-based approaches, minimizing weighted differences between common-item response functions or test characteristic curves, respectively.

### Equating

Two forms of score equating were examined:

- **True-score equating:** Establishes score correspondences based on expected test performance at equivalent levels of latent ability.
- **Observed-score equating:** Estimates score correspondences based on the marginal distributions of observed scores, using the Test 1 empirical ability distribution as the reference population.

The two approaches address different aspects of score equivalence and are therefore interpreted as complementary rather than interchangeable procedures.

## Software and Packages

The analysis was conducted in R using:

- `mirt` — IRT model calibration and parameter estimation.
- `equateIRT` — IRT linking and equating.
- `dplyr` and `tidyr` — data manipulation.
- `ggplot2` — data visualization.
- `knitr` and `kableExtra` — report tables and presentation.
- `patchwork` — figure composition.

## Reproducibility

The repository includes the analysis scripts, figures, and rendered HTML report.

The original source datasets and intermediate `.rds` analysis objects are not included. Consequently, the rendered report is provided for review, while full reproduction requires obtaining the source datasets, placing them in the expected project data directory, and executing the analysis workflow in sequence.

The R Markdown report documents the analytical procedures, results, and technical formulations used throughout the project.

## Project Report

The complete consulting-style report is available here:

**[View the rendered HTML report](https://jvilches0206.github.io/IRT-linking-and-Equating/report/Consulting_Report.html)**

The report includes the analytical rationale, model evaluation, linking and equating results, practical implications, limitations, and technical appendices documenting the 2PL model, linking methods, true-score equating, and observed-score equating.
