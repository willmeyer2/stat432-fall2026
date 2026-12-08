---
name: random-forest-regression
description: Use when explicitly asked to fit and evaluate a random forest for a numeric outcome in R, including prediction tasks with repeated observations.
---

# Random Forest Regression Analysis

## Activation and Objective

Use this skill when the user supplies it or asks for a random forest regression analysis. Identify the dataset, response, candidate predictors, prediction unit, and intended use from the request. The goal is to estimate how much an R regression forest improves prediction over a simple benchmark and to describe where its errors matter.

## Data Assessment and Preprocessing

1. Give the response its units. Check its range, missing values, and any special codes. Distinguish a valid zero from an unavailable measurement. Summarize exclusions in rows and in independent units.
2. Trace repeated IDs before removing records. Repeated listings of one recording may describe a single outcome. Repeated measurements at different concentrations on a plant carry information about its response. Resolve conflicting labels using the study design and record the rule.
3. Build a list of inputs available at the time of prediction. Keep identifiers alongside the data for joining and checking results. Exclude identifiers, derivatives of the response, and information collected after the outcome from the model inputs.
4. Within each fitting fold, learn any imputation, category encoding, and feature removal using its fitting rows. Apply that same transformation to assessment rows. Check unfamiliar categories, nonfinite values, constant columns, and matching column names and types. Forest inputs can usually stay in their original units.

## Validation Design

1. Reserve the final holdout before tuning. For new entities, keep all records from each entity together. When duplicate keys overlap, join their connected records into one group. For a forecast, put the assessment period after its fitting period.
2. Create development folds using the same grouping or time rule. Record seeds, row counts, and distinct group counts. Check that each assessment ID has one out-of-fold prediction per candidate in ordinary K-fold validation, and verify the required group or time separation.
3. Match the scoring unit to the question. Equal weight per measurement answers a different question from equal weight per patient or plant when group sizes vary. Choose the weighting before fitting and use it across all candidates.
4. Fit a benchmark on each fitting fold. Use its mean response for squared-error prediction. If absolute error is the primary loss, include the fitting-fold median. Score every candidate on the same assessment records.

## Candidate Forests

1. Vary the number of candidate inputs per split and the node-size setting over a feasible grid. Cap the candidate count at the number of available inputs. Record the tree count, resampling fraction, replacement rule, split search, seed, and any child-size constraint.
2. With RLT, request regression, bootstrap sampling with replacement, and reinforcement disabled. Its `nmin` controls when a parent node may split. Retrieve point predictions from `predict(fit, new_x)$Prediction`.
3. Check tree-count stability on development data. Compare validation error using a smaller and larger ensemble at the same settings. If the winner changes, examine the magnitude of the differences before expanding the grid. Out-of-bag error can supplement grouped validation, although a related observation can remain in a tree’s bootstrap sample.

## Model Selection and Evaluation

1. Choose the loss before comparing settings. For ordinary row-weighted RMSE, pool the squared out-of-fold errors across assessed rows, take their mean, then take the square root. Retain the fold-level results so a single large or unusual fold is visible.
2. Compare RMSE and MAE. When they favor different settings, select using the stated primary loss and report what the alternative would gain. Look at paired differences on the same folds before interpreting a small advantage. If a candidate fails a fold, record the cause and fix or exclude that candidate before comparing complete results.
3. Refit the selected specification on all development rows. Match final predictions to holdout IDs, check their order and finiteness, and apply any predeclared bounds consistently. Report RMSE, MAE, and predictive R². For R² use the holdout mean in the denominator. If the holdout response is constant, report R² as undefined.
4. Quantify an improvement claim by comparing predictions on the same observations. For a grouped bootstrap, sample whole holdout groups with replacement and carry both models’ predictions along for each draw. Report the number of groups and state that the interval conditions on the trained models.

## Visualization and Interpretation

1. Plot observed against predicted values with a diagonal reference line. Use binned counts when points overlap. For relevant outcome ranges, give counts, mean observed values, mean predictions, and signed error. A few rare extreme cases warrant a different interpretation from a systematic miss spanning hundreds of observations.
2. If a decision uses the predicted score itself, assess average outcomes within bands of predicted scores as well. Keep that question distinct from asking how far the model missed cases whose actual outcomes turned out to be extreme. Use holdout diagnostics to describe limitations. Any subsequent redesign needs a fresh evaluation.
3. For permutation importance, change one held-out input and measure the change in the chosen loss. Shuffle at the level where the input varies. Treatment can travel with a whole plant, while experimental concentration may vary within plants. Check that the shuffle changed values. For close importance rankings, examine variation across repeated shuffles before assigning an order.
4. Describe what the fitted forest relied on. Correlated inputs can substitute for each other. A rise in error after shuffling a feature gives neither the direction of its association nor the effect of changing it in practice.

## Required Output and Quality Checks

1. Provide rerunnable R code, package versions, seeds, split counts, and a compact table of validation settings and errors. Identify the selected setting and give the corresponding holdout scores beside the benchmark.
2. Include a labeled error figure and a short interpretation in the outcome’s original units. State the population and prediction setting that the holdout represents.
3. Verify the fold and holdout separation, benchmark calculation, prediction alignment, preprocessing of assessment data, and any reported uncertainty calculation. Distinguish executed checks from checks the reader still needs to run.
