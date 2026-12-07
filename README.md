# Fernway Kitchen: Churn Levers

**One decision memo that combines business intelligence, analytics and machine learning in R.**

> *"Churn is up. Marketing wants to expand the discount; Ops says it's deliveries.
> Which lever, how far, and what's it worth?"* (COO of Fernway Kitchen, a fictional subscription meal-kit company)

**[Read the report](https://YOUR-USERNAME.github.io/fernway-churn-levers/report.html)**

## The answer (seed 2026)

| Lever | Recommendation | Annual value |
|---|---|---|
| Marketing | **Cut loyalty-discount spend by 68%** by targeting customers above 5.3% predicted monthly churn; retains about the same number of customers (−1%). Reject the expansion to 50%. | ≈ $266K |
| Operations | **Reduce Southwest late deliveries by 66%** (19.6% → 6.7%); Southwest monthly churn falls from 3.44% to 2.42%. | ≈ $90K |

## What it shows

| Skill | Where |
|---|---|
| Data generation from probability distributions (no hard-coded data) | `R/simulate_data.R` |
| Reusable, documented helper functions | `R/helpers.R` (printed in the report) |
| Data dictionaries computed from the data | `R/data_dictionary.R` → report §2.2 |
| BI: KPIs, trends, regional comparison | report §3 |
| Analytics: driver analysis, mediator (late box → tickets) | report §4 |
| ML: grouped train/test split, 5-fold CV, logistic regression vs random forest, lift | report §5 |
| Model validation against known ground truth | report §5.3 |
| Scenario modelling and optimisation into a dollar decision | report §6 |

## Run it

```r
# R 4.2 or newer, plus Quarto (bundled with recent RStudio)
install.packages(c("tidyverse", "rsample", "ranger", "knitr", "rmarkdown"))
```

Open `fernway-churn-levers.Rproj` in RStudio, open `report.qmd`, click **Render**.
The data are generated fresh on every render (about 30 seconds).

## Structure

```
fernway-churn-levers/
├── report.qmd               # the memo: prompt → BI → analytics → ML → decision
├── R/
│   ├── simulate_data.R      # data generator + ground-truth parameters
│   ├── helpers.R            # reusable functions
│   └── data_dictionary.R    # column descriptions
├── data/                    # CSVs written by the report (git-ignored)
└── fernway-churn-levers.Rproj
```

*All data are synthetic. Fernway Kitchen is fictional.*