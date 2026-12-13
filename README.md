# 7COM1079 — Water Potability Analysis (Group 90)

**Module:** 7COM1079-0901-2025 — Team Research and Development Project (University of Hertfordshire)  
**Dataset:** #82 — Kaggle Water Quality / Potability (`water_potability.csv`, Kadiwal, 2021)

## Research Question
Is there a difference in the proportion of potable water samples between samples with pH within the recommended range (6.5–8.5) and samples with pH outside this range?

## Repository Files
- `water_potability.csv` — Raw dataset (3,276 samples; 2,785 with recorded pH).
- `Analysis.R` — Data preparation, descriptive summaries, figures, and chi-squared / two-proportion hypothesis tests.
- `Rscript.log` — Console output log from `Analysis.R`.
- `Figure1_proportion_potable_by_ph_group.png` — Bar chart comparing potable proportions by pH group.
- `Figure2_histogram_ph.png` — Histogram of pH values with normal curve overlay and 6.5–8.5 thresholds.
- `7COM1079_Final_report_water_potability.docx` — Group final report.
- `Water-potability.Rproj` — RStudio project file.

## Reproducing the Analysis
Requires R with the `tidyverse` package installed:

```bash
Rscript Analysis.R > Rscript.log 2>&1
```
