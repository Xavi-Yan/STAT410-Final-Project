# STAT 410 · Regression analysis in R

**Xavier Yan** · R coursework and a team benchmark of AI response latency

## Featured project · AI model response time on sports prompts

The team sent 50 sports prompts to three hosted model endpoints, yielding 150 timed responses. My contribution was the focused regression analysis in Section 2. I used `readr` and `dplyr` to prepare the benchmark data, `ggplot2` to visualize latency, and `lm()` to fit multiple regression models with a model-by-prompt-length interaction.

**Result.** The log-latency fit reduced the largest Cook’s distance from 0.58 to 0.26, though its residuals still had heavy tails. For an average-length prompt of the same category and difficulty, fitted latency for the ERNIE endpoint was about 47% higher than for Gemini. The joint partial F-test found little evidence that the effect of prompt length differed by endpoint (p = 0.96).

| Read | R Markdown |
| --- | --- |
| [Individual contribution · Focused regression analysis](final-project/individual-analysis.pdf) | [Individual analysis](final-project/individual-analysis.Rmd) |
| [Team report · Two-page main text](final-project/team-report-main.pdf) · [Full submission with appendix](final-project/team-report-with-appendix.pdf) | [Team report](final-project/team-report.Rmd) |

## R labs

| Lab | Methods | Files |
| --- | --- | --- |
| 02 · Simple linear regression | Derive OLS estimates and check them with `lm()`. Compute ANOVA, confidence intervals, and prediction bands. | [R Markdown](labs/02-simple-regression/simple-regression.Rmd) · [PDF](labs/02-simple-regression/simple-regression.pdf) · [Worksheet](labs/02-simple-regression/worksheet.pdf) |
| 04 · Vehicle weight and fuel economy | Diagnose influential observations, evaluate a Box–Cox transformation, and bootstrap the slope. | [R Markdown](labs/04-fuel-economy/fuel-economy.Rmd) · [HTML](labs/04-fuel-economy/fuel-economy.html) · [Worksheet](labs/04-fuel-economy/worksheet.pdf) |
| 07 · Multiple regression diagnostics | Interpret interaction terms, compare nested models with a partial F-test, and assess collinearity with VIFs. | [R Markdown](labs/07-multiple-regression/multiple-regression.Rmd) · [PDF](labs/07-multiple-regression/multiple-regression.pdf) · [Worksheet](labs/07-multiple-regression/worksheet.pdf) |

## Reproduce locally

Both final-project reports use the [submitted benchmark CSV](final-project/data/benchmark-results.csv). Each row records one prompt–endpoint run, including prompt metadata, latency, and a quality score. The labs use built-in R datasets and a small example defined in the notebook. Rendering uses local data and requires no API credentials.

Install R and Pandoc (usually bundled with RStudio). PDF output also requires LaTeX. Install the R packages from the R console.

```r
install.packages(c("rmarkdown", "knitr", "readr", "dplyr", "ggplot2", "MASS", "car"))
```

Then run from the repository root. Change the input path to render another notebook. The team source renders the report with its appendix.

```sh
mkdir -p build
Rscript -e 'rmarkdown::render("final-project/individual-analysis.Rmd", output_dir = normalizePath("build"))'
```
