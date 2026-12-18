# Predicting work-from-home rates in North Carolina

**Darya Klincheva** · MSc Data Science and Marketing Analytics · R

I wrote all the R code for this four-person assignment. Our group report examined how an electricity utility could identify neighbourhoods where remote work might affect daytime demand.

**The models were least accurate where remote work was most common.** Among the 50 test tracts with the highest observed rates, an average of 37.6% of workers worked from home. Ordinary least squares predicted 27.4% on average and principal component regression predicted 26.9%.

![Prediction errors by observed work-from-home decile. In the highest group, RMSE reached 14.1 points for OLS and 14.8 points for PCR.](errors_by_decile.png)

## Did reducing the number of predictors help?

I fitted both models on 1,998 census tracts and evaluated them on 500 held-out tracts. Each tract has the same weight. Errors are in percentage points.

| Estimate | Root mean squared error | Mean absolute error |
| --- | ---: | ---: |
| Training mean | 10.78 | 8.77 |
| Ordinary least squares (35 predictors) | **6.78** | **4.94** |
| Principal component regression (7 components) | 6.89 | 4.96 |

Seven components captured **69.0% of the variation in the predictors**. Reducing the regression to seven terms cost 0.11 points of RMSE on this split. Computing those components still requires all 35 input variables.

## Could a utility use the rankings?

I added two checks for this portfolio version.

- **Prioritising areas.** When each model selected its 50 highest predictions, each list included 32 of the 50 tracts with the highest observed rates. A random list would include five on average.
- **Testing unfamiliar counties.** The original random split included all 91 test counties in training. In a separate ten-fold check within the training data, I held out entire counties. RMSE was 7.29 for ordinary regression and 7.32 for principal component regression.

I would use the rankings to prioritise areas for further study. Estimating daytime electricity demand would require local consumption data.

## Methods and data

The [R analysis](analysis.R) covers missing values, descriptive correlations, standardised PCA, a log-transformation check, 1,000 bootstrap resamples and prediction errors by observed decile. The portfolio version adds the training-mean benchmark, mean absolute error and the two checks above.

The course sample draws on the [U.S. Census Bureau’s 2020–2024 American Community Survey](https://www.census.gov/data/developers/data-sets/acs-5year/2024.html). The outcome is the share of workers aged 16 and over who worked from home. After excluding 28 small tracts and 146 incomplete records, 2,498 of 2,672 tracts remained. The original course CSV is excluded from this repository.

## Run the interactive report

Keep all five files together. Install the report packages once, open [remote_work.Rmd](remote_work.Rmd) in RStudio and click **Knit**. The default report uses [aggregate results](summary.json) to recreate the charts and an interactive comparison of review list sizes.

```r
install.packages(c("ggplot2", "jsonlite", "knitr", "rmarkdown"))
```

<details>
<summary>Refit the models with the original course data</summary>

From the project directory, place a local copy of the course CSV named `a2_data_group_9.csv` beside the notebook and run the following commands. Keep that file out of Git. The refit does not overwrite the saved summaries.

```r
install.packages(c("pls", "boot", "dplyr"))
rmarkdown::render("remote_work.Rmd", params = list(refit = TRUE))
```

</details>
