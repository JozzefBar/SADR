# SADR

R scripts from seminars (`seminar/`) and assignments (`tasks/`).

HTML reports are not stored in the repository. Generate them from the `.R` files.

## Assignments

| # | Topic | Solution |
|---|-------|----------|
| 1 | Exploratory data analysis of penguin morphology | `tasks/Barcak_zadanie_1.R` |
| 2 | Confidence intervals for construction site consumption | `tasks/Barcak_zadanie_2.R` |
| 3 | Tests for normal distribution parameters | `tasks/Barcak_zadanie_3.R` |
| 4 | ANOVA and two-sample tests | `tasks/Barcak_zadanie_4.R` |
| 5 | Sensitivity of normality tests | `tasks/Barcak_zadanie_5.R` |
| 6 | Parametric, nonparametric and permutation tests | `tasks/Barcak_zadanie_6.R` |
| 7 | Correlation measures from linear to parabolic dependence | `tasks/Barcak_zadanie_7.R` |
| 8 | Regression model, residuals and influential points | `tasks/Barcak_zadanie_8.R` |
| 9 | Customer churn prediction with logistic regression | `tasks/Barcak_zadanie_9.R` |
| 10 | Medication errors questionnaire analysis | `tasks/Barcak_zadanie_10.R` |

The assignment texts are in `tasks/ZadanieN.pdf`.

## How to get the HTML report

The easiest way is RStudio:

1. Install [R](https://cran.r-project.org/) and
   [RStudio Desktop](https://posit.co/downloads/).
2. Download this repository and open an `.R` file in RStudio.
3. If RStudio shows a banner about missing packages, click **Install**.
4. Click **File → Compile Report...**, choose **HTML** and click **Compile**.

RStudio creates the HTML file next to the `.R` file and opens it.

Scripts load data with paths relative to their own folder, so the working
directory must be the script's folder.

## Packages

The assignment scripts use these packages from CRAN:

```r
install.packages(c(
  "readxl", "palmerpenguins", "mice", "psych", "moments", "DescTools",
  "Rmisc", "EnvStats", "RColorBrewer", "ggpubr", "rstatix", "nortest",
  "tseries", "perm", "ggplot2", "energy", "minerva", "corrplot", "car",
  "mctest", "leaps", "performance", "see", "ggfortify", "randtests", "MASS",
  "lmtest", "sandwich", "olsrr", "ResourceSelection", "caret", "pROC",
  "dunn.test", "vcd"
))
```
