# Visual Analytics & Machine Learning of Electric Vehicles in Washington State

An end-to-end R pipeline analyzing **304,258** electric vehicle registrations from the Washington State Department of Licensing (`data.wa.gov`, Dataset ID `f6w7-q2d2`). The workflow covers administrative data cleaning, hierarchical range imputation, colorblind-safe static and spatial visualizations, Random Forest classification, Permutation SHAP explainability, and an interactive R Shiny dashboard.

## Repository Contents
- `final_project_DVA.R` — Complete 4-part R script containing:
  - **Part 1 (Preprocessing & Audit):** Audits missingness, imputes 200,807 sentinel-zero electric range records via make-year medians, parses WKT GPS coordinates, engineers domain features, and exports `figures/fig0_preprocessing_audit.pdf`.
  - **Part 2 (Exploratory, Temporal & Spatial Visuals):** Generates brand range boxplots and bimodal histograms (`fig1_eda_distributions.pdf`), Pearson correlation heatmap (`fig2_correlation_heatmap.pdf`), 2011–2026 growth curves (`fig3_temporal_adoption.pdf`), and a Washington county `log10` choropleth map (`fig4_spatial_map.pdf`).
  - **Part 3 (Machine Learning & SHAP Explainability):** Trains a stratified `ranger` Random Forest classifier (32,000 train / 8,000 test; **Test ROC-AUC = 0.986**, **Accuracy = 92.8%**, **Macro F1 = 0.928**), exports ROC and confusion matrix plots (`fig5_ml_evaluation.pdf`), and computes exact Permutation SHAP attributions via `kernelshap` (`fig6_shap_importance.pdf`).
  - **Part 4 (Interactive Dashboard):** Launches a browser-based R Shiny, `bslib`, `plotly`, and `crosstalk` dashboard supporting real-time cross-filtering and linked lasso brushing (`fig7_dashboard_brushing.png`).
- `figures/` — Exported publication-ready vector PDFs (`fig0`–`fig6`) and dashboard screenshot (`fig7`).
- `output/` — Summary audit table (`missing_value_audit.csv`) and extracted report metrics (`report_metrics.txt`).

## How to Run
1. Open `final_project_DVA.R` in **RStudio** (R 4.2+ recommended).
2. Missing packages (`tidyverse`, `janitor`, `naniar`, `patchwork`, `scales`, `maps`, `ranger`, `kernelshap`, `shiny`, `bslib`, `plotly`, `crosstalk`) install automatically on first run.
3. Run Parts 1–3 sequentially (`Ctrl + Enter` / `Cmd + Enter`) to generate `data/ev_clean.rds`, `output/report_metrics.txt`, and `figures/fig0` through `fig6`.
4. Run Part 4 (or click **Run App** on the Shiny section) to launch the interactive web explorer locally.
