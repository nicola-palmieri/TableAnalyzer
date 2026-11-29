# Table Analyzer v2.00 — User Guide


The interface uses the shared Vetmeduni design: a burgundy navbar, green Home banner and metric strips, burgundy primary actions, white panels and input fields, a light gray workspace and dark text. The white Vetmeduni Austria logo appears at the navbar far right. Feedback uses green for success/running states, copper for warnings, burgundy for errors and gray for information. All branding assets are bundled for offline use.

This guide walks you through using Table Analyzer step by step. It is written for users with basic statistics knowledge. The goal is to get you from data upload to results and downloads with clear explanations of what each panel shows.

---

## Quick start

1. Install R packages listed in the README (`install.packages(c(...))`).
2. From the repo root, run `shiny::runApp(".")`.
3. Open **User guide** in the app for these instructions, then use the tabs in order: **Upload -> Filter -> Analyze -> Visualize** (Filter is optional).

Tip: If a categorical variable does not appear in dropdowns, go to the Upload tab, click **Edit column types**, and change it from Numeric to Categorical.

---

## Interface examples

These screenshots show the current application using its bundled synthetic example. The same shared colors apply to every analysis and visualization; scientific plot colors remain independently configurable.

[![TableAnalyzer Home with a burgundy navbar, green banner and institutional logo.](assets/home.png)](assets/home.png)

[![Upload page with the bundled example workbook and table preview.](assets/upload.png)](assets/upload.png)

[![One-way ANOVA controls and results in the current application.](assets/analysis.png)](assets/analysis.png)

[![PCA controls and figure using the shared interface theme.](assets/pca.png)](assets/pca.png)

[View the mobile Home example](assets/home-mobile.png).

## Data formats

- **Long format (preferred):** One row per measurement. Columns include identifiers (e.g., Subject, Group) and numeric measurements.
- **Wide format:** Two header rows: first row = variable/response names, second row = replicate labels. The app reshapes this to long format for you.
- **Example files:** `data/toy_animal_trial_data_long.xlsx` and `data/toy_animal_trial_data_wide.xlsx`. Use them to see the expected structure.
- **File types:** `.xlsx`, `.xls`, `.xlsm`. Maximum upload size: ~200 MB (as configured in `app.R`).

---

## Missing values

Missing values are allowed, but each analysis handles them differently:

- **Descriptive statistics:** Numeric summaries use `na.rm = TRUE` and missing counts are reported; categorical summaries keep NAs and count them.
- **ANOVA / LM / LMM:** Rows with missing values in any variables used by the model are dropped (complete-case per model/stratum).
- **Pairwise correlation:** Uses pairwise complete observations (each correlation uses rows where both variables are non-missing).
- **PCA:** Uses complete cases across the selected numeric variables and reports how many rows were excluded.

---

## Upload tab (step 1)

1. Choose **Upload format**, or click **Load example data** to load the bundled demo:
   - **Long format:** Standard long table.
   - **Wide format:** Two header rows; the app will reshape to long.
2. If uploading, select your Excel file. Pick the **Sheet** once detected.
3. For wide format, set **Replicate column name** (defaults to `Replicate`) and the app will convert to long. Upload controls appear directly in the sidebar, without expanders.
4. Review the dataset summary, preview table and validation messages.
5. **Edit column types:** Click **Edit column types** to reclassify numeric columns that represent groups (e.g., dose levels) as Categorical.  
   - If you cannot find a categorical variable in later dropdowns, come back here and change its type to **Categorical**.

What happens under the hood:
- Wide sheets are reshaped.
- Character/factor columns get ordered levels (numeric-aware sorting).
- Data is stored for downstream tabs once the preview is shown.

---

## Filter tab (step 2, optional)

1. Skip this step if you want to analyze the full dataset.
2. Select which columns to filter; all columns remain in the resulting table. Filter controls appear directly in the sidebar, without expanders.
3. Adjust filters:
   - Numeric: min/max boxes.
   - Categorical: multi-select pickers.
   - Logical: checkboxes.
4. NA handling:
   - **Drop rows with any NA in selected columns:** when checked, any row containing an NA in the columns you choose will be removed.
   - **Columns to check for NA:** pick which columns to enforce for NA removal (defaults to all).
5. The filtered preview updates live; this subset is passed to analyses.

Removing a column removes its filter. Clearing the column selection removes all
filters; adding a column again starts with its full range or all categories.

Tips:
- Use filtering to remove obvious outliers before modeling.

---

## Analyze tab (step 3)

General layout:
- **Select analysis type:** Top dropdown picks the module.
- **Advanced options → Stratify by:** Choose a grouping variable and (optionally) which levels to keep; analyses repeat per stratum.
- **Run analysis / Download results:** Run the analysis and export the outputs (text or `.docx` where available).

Module walkthroughs and widgets:
- **Descriptive statistics**
  - *Categorical variables:* Multi-select of factors/characters to count.
  - *Numeric variables:* Multi-select of numeric columns for means/SD/quantiles.
  - *Run analysis / Download results:* Compute and export the text summary.
- **One-way ANOVA**
  - *Response variables:* Choose one or more numeric outcomes.
  - *Categorical predictor:* Choose the grouping factor.
  - *Order of levels (first = post-hoc reference):* Reorder factor levels; the first is used for reference-vs-others post-hoc comparisons. The Type III model uses sum-to-zero contrasts.
  - *Stratify by (advanced):* Optional; repeats the analysis per stratum..
  - *Run analysis / Download results:* Fit ANOVA and export tables/post-hoc/diagnostics.
- **Two-way ANOVA**
  - *Response variables:* One or more numeric outcomes.
  - *Categorical predictor 1 (x-axis):* First factor.
  - *Categorical predictor 2 (lines):* Second factor.
  - *Order of levels (first = post-hoc reference) for each factor:* Set the level order separately. Type III tests use sum-to-zero contrasts.
  - *Stratify by (advanced):* Optional; repeats the analysis per stratum.
  - *Run analysis / Download results:* Fit models and export.
- **Linear Model (LM)**
  - *Response variable(s):* One or more numeric outcomes.
  - *Categorical predictors:* Factors to include as fixed effects; each gets a level-order control. Type III tests use sum-to-zero contrasts, so coefficients represent deviations from the grand mean rather than comparisons with a reference level.
  - *Numeric covariates:* Continuous covariates.
  - *Interactions:* Choose two-way interactions among categorical predictors.
  - *Formula preview:* Shows the configured model formula in the main content area.
  - *Stratify by (advanced):* Optional per-group fits.
  - *Run analysis / Download results:* Fit LM(s), show summaries and diagnostics, export `.docx`.
- **Linear Mixed Model (LMM)**
  - Same as LM plus:
  - *Random intercepts:* Grouping factors for random intercepts.
  - *Nest random effects in selection order:* Treat selected random effects as nested.
  - *Run analysis / Download results:* Fit LMM(s), show fixed/random effects, ICC, diagnostics, export `.docx`.
- **Pairwise correlation**
  - *Numeric variables:* Select ≥2 numeric columns for the matrix.
  - *Stratify by (advanced):* Optional; computes a matrix per group.
  - *Run analysis / Download results:* Compute correlations (and later plots) and export text.
- **Principal Component Analysis (PCA)**
  - *Numeric variables:* Select ≥2 numeric columns; rows missing any selected variable are dropped for PCA.
  - Stratification is disabled (PCA uses one common coordinate system).
  - *Run analysis / Download results:* Compute PCA, view summary/loadings, see excluded-row counts, export text.

---

## Visualize tab (step 4)

The tab shows only the visuals that match the most recent analysis. Figures omit titles and subtitles for manuscript use; axis labels, legends, facet/group strips and statistical footnotes remain. Valid appearance changes update the plot automatically. Use **Reset** to restore the current figure's appearance and automatic layout recommendations while keeping your uploaded data, filters and fitted analysis. The **download icon at the top right** of the plot panel saves the current valid figure as a PNG at 300 dpi. Analysis results have their own top-right download icon for reports; hover over an icon to see its download title. Use **Run analysis** in Analyze when you change the statistical model or its input data.

### Descriptive visualizations
- **Plot type:** Categorical barplots, numeric boxplots, or numeric histograms.
- **Categorical barplots:** Toggle counts vs proportions; set panel width/height; choose grid rows/cols; customize colors (by stratification group); base font size; optional common legend with position.
- **Numeric boxplots:** Toggle raw points and outlier highlighting; choose a column to label outliers; set panel size; grid rows/cols; color palette; base font size; optional common legend.
- **Numeric histograms:** Toggle density vs counts; set panel size; grid rows/cols; color palette; base font size; optional common legend.

### ANOVA visualizations (one-way, two-way)
- **Plot type:** Lineplots (mean ± SE), barplots (mean ± SE), or boxplots.
- **Lineplot options:** Connect means, show jittered points (one-way); connect means, dodge grouped means (two-way).
- **Axis/options:** Share y-axis across subplots, jitter density (two-way), subplot size, layout controls for arranging responses/strata.
- **Styling:** Color palette, base font size, optional common legend (two-way).

### Pairwise correlation visualizations
- **Plot type:** Pairwise scatterplot matrix (`GGally::ggpairs`).
- **Size and layout:** Set plot width/height; if stratified, choose grid rows/cols for multiple matrices.
- **Styling:** Color palette by group, base font size.

### PCA visualization
- **Colour points by:** Grouping variable (limited to ≤10 levels); optional group ellipses.
- **Label points by / Label size:** Pick a column for point labels and adjust text size.
- **Shape by:** Grouping variable for point shapes (≤10 levels).
- **Facet by:** Split the biplot into panels by a grouping variable.
- **Layout:** Choose rows/cols when faceting; set plot width/height.
- **Loadings:** Toggle arrows for variable loadings; adjust loading arrow scale.

If a control references a grouping variable that does not appear, return to **Upload -> Edit column types** and set that column to **Categorical**, then rerun the analysis.

---

## Interpreting outputs

### Descriptive summary
- **variable:** Column name (and group if stratified).
- **n_missing / complete_rate:** Missing count and percent complete.
- **n_unique / n_singletons:** Category counts (factors).
- **top_counts:** Most common categories with counts.
- **mean / sd / p0 / p25 / p50 / p75 / p100:** Average, spread, and percentiles (numeric).
- **cv:** Coefficient of variation (% of mean; higher = more variability).
- **outliers:** Count beyond 1.5 × IQR.
- **distribution:** Best-fitting family among Normal, Log-normal, Gamma, Weibull, Exponential.
- **skewness / kurtosis:** Shape diagnostics (0 ≈ Normal).

### ANOVA, LM, LMM
- **Effect/Term:** Predictors tested.
- **F/Chi-square, df, Pr(>F) or p-value:** Test statistic and significance.
- **Coefficients table:** Estimates, standard errors, t/z, p-values.
- **Random effects (LMM):** Grouping factor variance and SD.
- **ICC (LMM):** Intra-class correlation (share of variance due to groups).

### Correlation
- **Correlation matrix:** Pairwise coefficients (uses pairwise complete observations).
- **GGpairs grid:** Scatterplots, densities, and correlation annotations.

### PCA
- **Explained variance:** Percent variance by component.
- **Scores plot:** Samples in PC space.
- **Loadings:** Variable contributions; optional arrows/labels.

---

## Downloads

- **Summary text:** Descriptive stats as plain text.
- **ANOVA/LM/LMM:** Tables plus `.docx` reports.
- **Plots:** PNG files (300 dpi) with configurable size.

---

## Troubleshooting and tips

- **Categorical variable missing from dropdowns:** Go to **Upload -> Edit column types** and set it to **Categorical**, then rerun.
- **Wide upload errors about duplicates:** Ensure header pairs (variable, replicate) are unique.
- **Too many missing rows:** Check filters; consider removing variables with heavy missingness.
- **Stratification drops data:** Verify the chosen group has more than one non-missing level in filtered data.
- **Performance:** Large Excel files load more slowly; reduce columns or rows if possible.

Need more help? Open an issue with your dataset description (no sensitive data) and the steps you took.

## Shared controls

TableAnalyzer and MicrobiomeAnalyzer share their navbar branding, Home layout,
sidebar width, compact widgets and figure styling.
Click the application name to return Home while keeping the current session.

Open a sidebar section by clicking its heading. Visualization controls follow
**Analysis setup**, **Plot options**, **Plot size**, **Colors**, and **Text and
legend**. Plot options also contains the available grid layout controls. Valid
appearance changes redraw the figure automatically. The statistical methods and
available analyses remain specific to TableAnalyzer; models still run with
**Run analysis** in Analyze. If a manual grid is invalid, the app shows a warning
and retains the previous valid figure and its dimensions.

Question-mark help buttons explain individual controls. They work with the
keyboard and can be dismissed with Escape. In **Colors**, open a swatch to choose
from the shared palette; use arrow keys and Enter when operating the picker with
the keyboard. Expand **Plot size** to change the existing pixel dimensions, and
**Text and legend** to set the base font size and available legend controls.
