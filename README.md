# Model Performance under Noise and Non-linearity

A simulation-based study investigating how noise levels and underlying functional relationships affect the predictive performance of Ordinary Least Squares (OLS), k-Nearest Neighbors (kNN), and Random Forest regression.

Developed as a group project for **STAT 404 | Design and Analysis of Experiments** at The University of British Columbia.

## Experimental Design

- **Factors:** Model type, noise level (low/high), and relationship type (linear/quadratic).
- **Design:** Split-plot factorial experiment with 40 independently generated datasets, each containing 1,000 observations.
- **Evaluation:** 120 model evaluations using shared 80/20 train-test splits and five-fold cross-validation for hyperparameter selection.
- **Response:** Noise-free RMSE, measuring prediction error against the true underlying regression function.

## Statistical Analysis

A split-plot ANOVA was conducted on log-transformed noise-free RMSE to account for within-dataset dependence. Model diagnostics, interaction effects, and pairwise treatment contrasts were used to assess performance across experimental conditions.

## Key Findings

- OLS substantially outperformed kNN and Random Forest on linear data.
- On quadratic data, OLS produced approximately 7–17 times greater geometric mean error than the nonlinear alternatives.
- No statistically significant differences were detected between kNN and Random Forest within the tested scenarios.
- Significant interaction effects demonstrated that relative model performance depends on the underlying data-generating process.
![Model performance across experimental conditions](results/figures/model_performance.png)
## Repository Structure

- `src/data_generation/` : Synthetic data generation and seed management.
- `src/models/` : Model training, hyperparameter tuning, and evaluation.
- `src/analysis/` : ANOVA, diagnostics, and treatment contrasts.
- `results/` : Experimental results, statistical tables, and visualizations.
- `docs/` : Project proposal.

## Reproducibility

The project is implemented in R, using `FNN`, `ranger`, and `tidyverse`. Random seeds are controlled, and dependencies are managed through `renv`.

## Contributors

- Nusaiba Morshed
- Aarav Mahajan
- Jianchi Jin
- Emese Soti
