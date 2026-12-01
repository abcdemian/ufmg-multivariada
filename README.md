# Análise Multivariada — Credit Card Dataset

Collaborative R / Python + Quarto project for multivariate analysis of the [Kaggle Credit Card Dataset](https://www.kaggle.com/datasets/arjunbhasin2013/ccdata).

## Project Structure

```text
trabalho/
├── _quarto.yml            # Shared Quarto report settings
├── data/
│   └── raw/               # Downloaded CSV (gitignored)
├── R/
│   ├── 00_download_data.R # Fetches dataset anonymously from Kaggle
│   └── 01_eda.R           # Cleaning and exploratory data analysis on raw CSV
├── python/                # Optional Python scripts
├── outputs/
│   └── figures/           # Exported plots (e.g., for Google Slides)
├── sections/              # Modular Quarto sections (edit separately to avoid merge conflicts)
└── report.qmd             # Full report (combines sections/)
```

## Getting Started

### 1. Restore packages
- **R:** If `renv.lock` is present, run `renv::restore()` in R.
- **Python (optional):** Run `uv sync` (or activate your `.venv`).

### 2. Download raw data
Run from R (no Kaggle account needed):
```r
source("R/00_download_data.R")
```

### 3. Run EDA or render the report
```r
source("R/01_eda.R")
```
```bash
quarto render report.qmd
```

## Collaboration Guidelines
- **Never commit `data/raw/`** — regenerate it with `R/00_download_data.R`.
- **Edit your own section** under `sections/` on a separate Git branch to avoid merge conflicts.
- `here::here()` resolves to this project folder automatically via `.git/`.
