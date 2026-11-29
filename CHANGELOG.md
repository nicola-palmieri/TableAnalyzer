# Changelog

## 2.00 — 2026-11-29

Summary of changes since version 1.10.

### Interface and workflow

- Adopted the shared VetmeduniAppTemplate, institutional branding and a consistent Home, navigation, sidebar and result-header layout across the Analyzer apps.
- Simplified Excel uploads with a dedicated **Load example data** button, a larger **Example layout** modal and a column-type editor shown after loading. Improved wide-format header handling and recovery from failed files or sheets.
- Added dataset metric strips to Upload and Filter, aligned table controls and added a Filter Reset action while retaining automatic numeric, categorical, logical and missing-value filtering.
- Standardized control terminology, one-control-per-row sidebars, conditional PCA options, compact interaction selection and model formula previews in the main results area. Response selections survive single/multiple mode changes.
- Made **Order of levels** ordering-only: all levels remain included, only complete permutations change the order, and valid orders and reference levels are preserved. Use Filter to exclude observations.

### Statistical correctness and reports

- Corrected response- and stratum-specific complete-case model data, empty factor levels, sum-to-zero contrasts and invalid model handling. Successful models remain available when other responses or strata fail.
- Preserved the explicitly selected Dunnett reference before complete-case exclusions. Unavailable references produce an explanation in results and Word reports instead of silently substituting another reference or drawing significance annotations.
- Kept estimable regression coefficients available when Type III tests fail; preserved mixed-model warnings, random-effect summaries and ICC results. Corrected ICC denominators and retained raw p-values independently of display formatting.

### Figures, exports and distribution

- Matched ANOVA figures and annotations to fitted observations and comparison identities; corrected numeric factor labels, PCA shape mappings, plot limits and outlier labels. Added optional jitter overlays, compact grid recommendations and consistent legend defaults while preserving manual layouts.
- Removed redundant PCA/correlation plot selectors, improved dimensions and color controls, and added a visual grouping guide. Improved stale-result handling and guarded analysis downloads after data or configuration changes, preserving existing PNG and Word formats.
- Consolidated local installation and launch instructions, bundled the shared template, retired the hosted-app launch link and expanded statistical regression tests and desktop/mobile browser checks.
