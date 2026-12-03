# Insurance Cost Drivers

Econometric analysis in R of **what drives medical costs, and what a health insurer can legally price on**.

Final group project for *Fundamentals of Econometric Models* at TBS Education (Bachelor in Management, Data Science for Business track), Fall 2026. I led the R analysis: data cleaning, model building and diagnostics.

## Business question

US law (the Affordable Care Act) only lets insurers price on age, tobacco use, region and family size. Health factors such as BMI and gender are not allowed. So:

1. What drives medical costs, and by how much?
2. Does the cost of smoking depend on obesity?
3. If we price only on legal factors, who is overpriced and who is underpriced?
4. Can we flag future high-cost customers early, for prevention?

## Data

[Medical Cost Personal Dataset](https://www.kaggle.com/datasets/mirichoi0218/insurance) (Kaggle). 1,338 rows; 1 exact duplicate removed, leaving **1,337 customers**.

| Variable | Description |
|---|---|
| `charges` | Annual medical costs in USD (outcome) |
| `age`, `sex`, `bmi`, `children`, `smoker`, `region` | Explanatory variables |
| `obese` | Created: BMI ≥ 30 (WHO definition) |
| `high_cost` | Created: top 25% of charges (above about $16,658) |

The data is semi-synthetic, BMI is an imperfect health measure, and the results are associations, not causal effects.

## Methods

- **OLS models built step by step:**
  - **M1:** smoker only
  - **M2:** all variables
  - **M3:** + age²
  - **M4:** + smoker × obese interaction (final model)
- **Diagnostics:** residual plots, Breusch-Pagan test, robust (HC1) standard errors, VIF, Cook's distance
- **Model comparison:** nested F-tests, adjusted R², AIC and BIC
- **Legal pricing model:** only the factors the ACA allows (age, age², smoker, region, children), used to simulate a legal premium for each customer
- **Logistic regression:** probability of becoming a high-cost customer, with odds ratios and a confusion matrix

## Key results

| Finding | Result |
|---|---|
| Smoking effect (M2) | **+$23,847** per year, p < 0.001 |
| Smoking effect without / with obesity (M4) | **+$13,405 / +$33,213**, about 2.5× more with obesity |
| Smoker × obese interaction | **+$19,809** (95% CI: $18,622–$20,995) |
| Adjusted R², M2 → M4 | **0.749 → 0.865** |
| Breusch-Pagan p-value, M2 → M4 | **< 0.001 → 0.95** (heteroskedasticity removed) |
| Sex effect | Alone +$1,405 (p = 0.03); once smoking is controlled for, about 0 (p = 0.89). Omitted-variable bias |
| Legal pricing gap | Normal-weight smokers pay **about $10,400** more than their expected cost; smokers with obesity pay **about $9,300** less |
| Logistic model | Smoking multiplies the odds of being high-cost by **about 210**; accuracy **92.5%** |

![Interaction plot](images/interaction_plot.png)

![Diagnostics before and after the interaction](images/diagnostics_m2_vs_m4.png)

![Cross-subsidy under legal pricing](images/cross_subsidy.png)

**Recommendation:** where price cannot follow cost, reduce the cost, through voluntary prevention programmes for the highest-cost group. The logistic model can flag at-risk customers early.

## How to run

1. Put `analysis.R` and `insurance.csv` in the same folder (or open the folder as an RStudio project).
2. Run `analysis.R`. It installs any missing packages automatically. Section 9 of the script saves the three figures shown above into `images/`.

**Packages:** `car`, `lmtest`, `sandwich`, `stargazer` (R 4.6)

## Repository structure

```
├── analysis.R            # full analysis: cleaning, OLS models, diagnostics, legal pricing, logistic regression
├── insurance.csv         # dataset
├── Report_Insurance.pdf  # final report
├── images/               # figures created by section 9 of analysis.R
└── README.md
```

## Team

Sylvia Richardson Group: Artemii Zemlianskii, Juan Barros Guzman, Hanine Marrouchi, Natalie Tabar.


