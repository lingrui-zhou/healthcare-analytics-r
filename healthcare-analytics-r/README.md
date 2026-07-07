# Healthcare Data Analytics in R

Seven applied analytics projects working with hospital and patient-level datasets in R, completed as part of the MS in Healthcare Decision Analysis program at USC. Together they cover the full analytics workflow — from raw, messy hospital admissions data through cleaning, transformation, statistical testing, and visualization.

**Live reports:** https://USERNAME.github.io/healthcare-analytics-r/ *(replace USERNAME after enabling GitHub Pages — see below)*

## What's demonstrated

- **R / tidyverse** — dplyr, tidyr, ggplot2, stringr, lubridate, readr, broom
- **Data cleaning** — missing data analysis, outlier handling, text standardization on messy hospital admissions records
- **Data wrangling** — filtering, reshaping (wide ↔ long), string manipulation, multi-table joins
- **Statistical analysis** — t-tests, Wilcoxon tests, chi-square tests, correlation, linear regression with interaction terms
- **Visualization** — time series, faceted plots, boxplots, trend lines, custom ggplot2 theming

## Projects

| # | Project | Focus |
|---|---------|-------|
| 01 | [Data Subsetting](docs/01-data-subsetting.html) | Exploring a 2,000-patient cost dataset: column selection, row filtering, combined conditions, renaming at scale |
| 02 | [Hospital Data Cleaning](docs/02-data-cleaning.html) | Cleaning messy admissions data: missing-value analysis, numeric cleaning, text standardization, validated subsets |
| 03 | [Data Manipulation](docs/03-data-manipulation.html) | Reshaping between wide and long formats, string manipulation, joining multiple hospital tables |
| 04 | [Data Summarization](docs/04-data-summarization.html) | Department-level aggregation, distribution analysis, resource utilization, temporal and occupancy summaries |
| 05 | [Data Analysis](docs/05-data-analysis.html) | Medication classes and factors, numeric/factor handling, working with dates via lubridate |
| 06 | [Statistical Analysis](docs/06-statistical-analysis.html) | Hypothesis testing on treatment costs and length of stay: t-tests, Wilcoxon, chi-square, regression with interactions |
| 07 | [Data Visualization](docs/07-data-visualization.html) | Patient outcome time series across hospital units: faceting, trend smoothing, custom scales and themes |

Each report is a knitted R Markdown document with code, output, and plots inline. The extracted source code for each project lives in [`/R`](R/).

## Repository structure

```
├── docs/        Rendered HTML reports (served via GitHub Pages)
│   └── index.html   Portfolio landing page
├── R/           Extracted R source for each project
└── README.md
```

## Viewing the reports

The rendered reports are best viewed through GitHub Pages:

1. Push this repo to GitHub
2. Go to **Settings → Pages**
3. Under **Build and deployment**, set Source to *Deploy from a branch*, branch `main`, folder `/docs`
4. Your portfolio will be live at `https://USERNAME.github.io/healthcare-analytics-r/`

## Notes

Source datasets (hospital admissions, healthcare costs, patient outcomes) were provided as course materials and are not redistributed here. All results, tables, and plots are preserved in the rendered reports.

---

**Lingrui (Mikey) Zhou** · MS Healthcare Decision Analysis, USC · [LinkedIn](https://www.linkedin.com/in/YOUR-LINKEDIN)
