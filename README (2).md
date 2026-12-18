![Exploring price dynamics in the automobile market](car-price-cover.jpeg)

# Exploring Price Dynamics in the Automobile Market: An Econometric Approach

Does body type interact with drive wheel, does the effect of engine size change above 150 cubic inches, and are price and horsepower determined together?

This is the econometric paper: three hypothesis tests on the same 205 cars (body type against drive wheel, a structural break at 150 cubic inches, and price against horsepower as simultaneous equations). For classical regression and model selection on this data, see [car-price-regression](https://github.com/Hamsa-Elasaal/car-price-regression).

## The question

Three questions on one table of car specifications and prices:

1. If car body type and drive wheel change at the same time, does that affect the price?
2. Does the effect of engine size on price differ below and above 150 cubic inches?
3. Is there a simultaneous relationship between price and horsepower, and to what extent do engine size and body type explain their joint determination?

## The data

205 cars from the Geely Auto "Car Price Prediction" dataset on Kaggle, 26 columns, which the report counts as 10 categorical and 15 numerical variables plus the price. Price runs from 5,118 to 45,400, a wide range that the report puts down to differences in brand, engine size and features. Engine size, price and horsepower are all right-skewed.

The data and its dictionary are in this repository: [`CarPrice_Assignment.csv`](CarPrice_Assignment.csv) and [`Data Dictionary - carprices.xlsx`](Data%20Dictionary%20-%20carprices.xlsx).

**Cleaning.** There are no missing values and no duplicate rows. Outliers were found with the IQR rule and kept on purpose: every very expensive car is a sedan with at least 155 horsepower, an engine of at least 183 cubic inches and rear-wheel drive, so the report reads them as real luxury cars rather than data errors. Inconsistent spellings in `enginetype` were corrected, and the categorical variables were checked for empty or duplicated categories before any dummy was built.

## The method

**Q1, body type and drive wheel.** Dummies for `carbody` (base convertible) and `drivewheel` (base 4wd) plus the eight interaction terms between them. The first fit leaves several interaction terms unestimated, showing as NA, because those cells hold only a handful of cars, so the model is re-fitted on the three body types with enough observations, sedan (n = 95), hatchback (n = 60) and wagon (n = 25), with hatchback and 4wd as the base categories. The interaction model is then set against the same model without interaction, and the OLS assumptions are checked: adjusted GVIF for multicollinearity, Breusch-Pagan for homoscedasticity, Shapiro-Wilk and Anderson-Darling for normality, Durbin-Watson for autocorrelation, and a Ramsey RESET test for specification. Normality and homoscedasticity both fail, so log, square root and inverse transformations of price are tried in turn and compared on the same tests.

**Q2, the 150 cubic inch threshold.** A piecewise linear model, price = β₀ + β₁·enginesize + β₂·(enginesize − 150)·D with D = 1 above 150 cubic inches, tested on β₂. The same diagnostics are run, a Box-Cox plot puts λ close to 0 with the confidence interval excluding 1, so the model is re-estimated on log(price). Because heteroscedasticity and non-normal residuals survive every transformation, inference uses White's heteroskedasticity-robust standard errors.

**Q3, price and horsepower together.** A two-equation system: price on horsepower, engine size, body type and drive wheel, and horsepower on engine size, body type and city mpg. Identification is checked with the order and rank conditions, the horsepower equation is estimated by OLS, the price equation by 2SLS using the excluded instruments, and a Hausman test on the first-stage residual decides whether horsepower is endogenous.

## Main finding

**Body type and drive wheel do not interact.** All eight interaction coefficients are insignificant at 5%, and the interaction model buys little: R² 0.4867 and adjusted R² 0.4641 against 0.4571 and 0.4454 for the model without interaction, which also keeps four more degrees of freedom. The report's conclusion is to use the model without interaction:

price = 9,708.3 + 2,965.0·sedan + 879.4·wagon − 2,002.2·fwd + 7,626.1·rwd

Against a hatchback with 4wd, a sedan sells for about $2,965 more and a wagon for about $879 more, holding drive wheel constant; rear-wheel drive adds about $7,626 and front-wheel drive takes about $2,002 off.

**The 150 cubic inch threshold shows up only after the log transform.** In levels,

price = −6,516.88 + 154.30·enginesize + 25.07·(enginesize − 150)·D

so below 150 cubic inches each extra cubic inch adds about $154 to the price, and the differential slope above 150 is 25.07 with p = 0.24, not significant: in the original data there is no clear structural break (adjusted R² 76.34%). On log(price) the same split gives

log(price) = 7.6780 + 0.013660·enginesize − 0.006726·(enginesize − 150)·D

with p = 7.7e-06 on the differential slope, so the slope above 150 is significantly smaller than below it (adjusted R² 71.85%). The report's answer is therefore split: no break in the levels model, a break in the log model, which it treats as the better specification.

**Price and horsepower are jointly determined only in the log-log model.** The Hausman test on the first-stage residual fails to reject exogeneity in levels (p = 0.4297) and rejects it in log-log (p = 0.000252), so the log-log price equation is the one estimated by 2SLS. There a 1% rise in horsepower goes with a 0.39% higher price and a 1% rise in engine size with a 0.29% higher price, both significant. The horsepower equation has adjusted R² 81.9% and the price equation 79.57%.

In the raw data the strongest correlations with price are engine size (+0.87), curb weight (+0.84) and horsepower (+0.81), with car width (+0.76) and length (+0.68) behind them; the strongest negative ones are city and highway mpg (−0.70 each).

## This project and its sibling

Both car repos here work from the same 205-car dataset, so this one is worth reading next to the other:

- **[car-price-regression](https://github.com/Hamsa-Elasaal/car-price-regression)**: the classic multiple-regression project. Variable selection, checking the assumptions, diagnostics, comparing specifications, and which model fits best. The question is what determines a car's price.
- **car-price-econometrics** (this repo): the econometric paper. Does the body-type effect change with drive wheel (interaction), is there a break at 150 cubic inches (segmented regression), and is horsepower endogenous (Hausman, then 2SLS). The question is about the economics, not the fit.

## Tools used

R. `ivreg` for the two-stage least squares, `olsrr` for the residual and influence plots, `dplyr` for the data cleaning, with `lm` and the standard OLS diagnostics (GVIF, Breusch-Pagan, Durbin-Watson, Shapiro-Wilk, Anderson-Darling, Ramsey RESET, Box-Cox).

## How to run / reproduce

The script is `car-price-econometrics.R`, transcribed from the report's appendix, pages 43 to 60, where the code is printed as screenshots. It is a transcription and has not been run: the two `read_excel` calls in it point at the working spreadsheets the appendix uses. Load `CarPrice_Assignment.csv` instead, then rename the columns to the names the code uses (`enginesize` to `engine_size`, `carbody` to `car_body`, `drivewheel` to `drive_wheel`, `CarName` to `car_company`), and run the code in order: Q1 from the dummy and interaction models through the transformations, then Q2's piecewise model, then Q3's two equations, the identification checks, the Hausman test and the log-log 2SLS.

## Contents

- `README.md`: this file.
- `car-price-cover.jpeg`: the cover image above.
- `car-price-report.pdf`: the full report, 60 pages, with the R code in the appendix.
- `car-price-econometrics.R`: the R script, Q1 to Q3, transcribed from the appendix.
- `CarPrice_Assignment.csv`: the dataset, 205 rows and 26 columns.
- `Data Dictionary - carprices.xlsx`: the data dictionary for those 26 columns.
- `CARS price.pptx`: the slide deck for the project.

## Notes

- Every figure quoted above comes from the report in this repository, `car-price-report.pdf`.
- The report is included as submitted, with the four student ID numbers on its cover removed.
- The appendix shows the R code as screenshots; `car-price-econometrics.R` is a transcription of them, marked where a page edge cut a line.
- The dataset is public: "Car Price Prediction" on Kaggle, from Geely Auto. It is included here together with the dictionary that came with it.
- The transformations tried in Q1 and Q2 are reported as they were run; the log model is the one the report settles on, and it does not fully satisfy normality or independence either.

---

Hamsa Hani Elassal · [github.com/Hamsa-Elasaal](https://github.com/Hamsa-Elasaal)
