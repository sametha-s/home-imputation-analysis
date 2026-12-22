# Study Objective
To investigate the association between floor area and electricity consumption while adjusting for occupants. 

# Study Dataset
The dataset records montly electricity consumption, floor area and occupants for 80 households. 
Floor area is not recorded from some households; consumption and occupants are available for all.

| Variable | Description |
|:---------|:------------|
| home_id | Household identifier (H001 - H080) |
| floor_area_m2 | Floor area in square metres (blanks are missing values) |
| monthly_kwh | Monthly electricity consumption in kilowatt-hours (kWh) |
| occupants | Number of occupants in the household |

# Model and Working Rules
`monthly_kwh ~ floor_area_m2 + occupants` is used as the analysis model for every comparison. Separate copies of the dataset were created for each method and only `floor_area_m2` is imputed. 

\newpage
# Question 1(a): Audit the Missing Data

The dataset contains 80 households. Blank floor-area entries were imported as missing values rather than zero, since a home cannot have zero floor area. Table 1 shows the number and percentage of missing values for each variable.

```{=latex}
\begin{table}[H]
\raggedright
\label{tab:missing}
\begin{tabular}{@{}lrr@{}}
\hline
\textbf{Variable} & \textbf{Missing Count} & \textbf{Missing Percentage} \\
\hline
home\_id & 0 & 0 \\
floor\_area\_m2 & 19 & 23.75 \\
monthly\_kwh & 0 & 0 \\
occupants & 0 & 0 \\
\hline
\end{tabular}
\end{table}
```
Table 1: Missing Values by Variable

Only floor area has missing values: 19 of the 80 households (23.75%) did not record it. Consequently, a complete-case analysis of `monthly_kwh ~ floor_area_m2 + occupants` would use 80 households and discard 23.75%.


```{r, echo = FALSE}
md.pattern(raw_df[, c("floor_area_m2", "monthly_kwh", "occupants")], rotate.names = TRUE)
```
Figure 1: Missingness Pattern

Figure 1 shows the two missingness patterns where 61 households have all the variables recorded, and 19 households are missing only floor area.

# Question 1(b): Explore the missingness assumption

Table 2: Missing and Recorded Summary

| Missing | Count | Mean Monthly Consumption | Mean Occupants |
|:--------|:------|:-------------------------|:---------------|
| No | 61 | 491.61 | 3.26 |
| Yes | 19 | 548.08 | 3.84 |


**Observed Differences**: Households with a missing floor area used more electricity on average than those with a recorded area (548.08 kWh vs 491.61 kWh, a difference of about 56 kWh per month). Their mean number of occupants slightly higher (3.84 vs 3.26). These differences are modest, and with only 19 households in the missing group they may reflect chance variation.

**A plausible MAR explanation:** Households with higher electricity use may have been more likely to receive a shorter version of the survey, for example through their utility provider's high-usage programme, which did not ask for floor area. Under this explanation, whether area is missing depends only on recorded consumption: among households with the same consumption and number of occupants, the chance that area is missing does not depend on the home's actual size.

**A plausible MNAR explanation:** Owners of very large homes may be less likely to know their exact floor area, or less willing to report it, for example because large or irregular homes are harder to measure. In that case, missingness depends on the unrecorded floor area itself. Even among households with the same consumption and occupants, larger homes would be more likely to have a missing area.

**Why these comparisons cannot prove either mechanism:** The comparisons use only variables that were recorded for every household. They can show whether missingness is related to consumption or occupants, but MAR and MNAR differ in whether missingness is related to the missing floor areas themselves, and those values are never observed. The same observed pattern could arise under either explanation. For example, higher consumption in the missing group fits the MAR explanation directly, but it would also appear under the MNAR explanation, because larger homes tend to use more electricity. Similarly, the absence of a clear difference would not prove that data are missing completely at random, since a small sample may fail to detect a real relationship. The mechanism must therefore be treated as an assumption, and its consequences examined through a sensitivity analysis.

# Question 1(c): Complete-Case Model

Of the 80 households, 61 had a recorded floor area and were include while the 19 households with a missing floor area were excluded. The fitted model is:

$$\widehat{\text{monthly\_kwh}} = 114.13 + 2.20*\text{floor\_area\_m2} + 45.94*\text{occupants} $$
The floor area coefficient is 2.20 kWh per $m^2$ (SE = 0.32, 95% CI: 1.56 to 2.85, p < 0.001).

Among households with the same number of occupants, each additional square metre of floor area is associated with an average increase of about 2.20 kWh in monthly electricity consumption. The confidence interval lies entirely above zero, so the data provides strong evidence of a positive association between floor area and consumption once occupants are accounted for.

If whether floor area is missing depends on recorded consumption, the complete-case sample is selected partly on the outcome of the model. For example, if high-consumption households were more likely to have a missing area, the analysis would under-represent high-consumption homes, which can bias the estimated floor-area coefficient, typically by flattening the relationship, and the results would describe the households that reported their area rather than all 80. Discarding 19 households also reduces precision, because their recorded consumption and occupants are not used at all.

# Question 2(a): Effect of Mean Imputation

In a separate copy of the data, the 19 missing floor areas were replaced by the mean of the 61 recorded areas, 103.23 $m^2$. The mean of the filled variable is also 103.23 m², confirming that the observed mean is preserved, since every added value equals that mean. The standard deviation of floor area fell from 32.83 $m^2$ before filling to 28.61 $m^2$ after, about 13% lower, because the 19 filled values add no variation around the mean.

Fitting `monthly_kwh ~ floor_area_m2 + occupants` to all 80 households with mean imputation gives a floor-area coefficient of 1.53 kWh per $m^2$, with a naive standard error of 0.28. This estimate is noticeably smaller than the complete-case estimate of 2.20. The 19 filled households all have the same floor area but still differ in consumption, so they weaken the apparent relationship between area and consumption and pull the coefficient towards zero. The standard error is described as naive because the model treats the filled values as if they had been measured, so it does not reflect the uncertainty about the missing areas and overstates the precision of the estimate.

# Question 2(b): Regression Imputation

Using the 61 households with a recorded floor area, the imputation model is

$$\widehat{\text{floor\_area\_m2}} = 2.70 + 0.202 (\text{monthly\_kwh}) + 0.384(\text{occupants})$$
Each of the 19 missing areas was replaced by its predicted value from this equation, with no random residual added. Table 3 lists the first five filled households in original row order.

| Home ID | Imputed Floor Area ($m^2$) |
|:--------|:--------------------------:|
| H003 | 114.76 |
| H011 | 126.09 |
| H020 | 136.49 |
| H023 | 86.39 |
| H025 | 145.72 |
Table 3: First five regression-imputed floor areas

Fitting the analysis model to the regression imputed data gives a floor area coefficient of 2.57 kWh per $m^2$, with a naive standard error of 0.28.

```{r, echo = FALSE, message = FALSE, warning = FALSE}
plot(df_reg_imp$predicted_area, df_reg_imp$floor_area_m2,
    col = ifelse(df_reg_imp$imputed, "red", "grey40"),
    pch = ifelse(df_reg_imp$imputed, 17, 16),
    xlab = "Predicted floor area from imputation model (m²)",
    ylab = "Floor area used in analysis (m²)",
    main = "Recorded vs regression-imputed floor areas")
abline(0, 1, lty = 2)
legend("topleft", legend = c("Recorded", "Imputed"),
      col = c("grey40", "red"), pch = c(16, 17), bty = "n")
```
Figure 2: Recorded vs Regression-Imputed Floor Areas

Each imputed area lies exactly on the regression line, so it is the average area expected for a home with that consumption and number of occupants. Real homes vary around that average: in the recorded data, actual areas differ from the predicted values with a residual standard deviation of about 12.5 $m^2$. Leaving out this variation makes floor area look more closely tied to consumption than it really is. That is why the floor-area coefficient rises from 2.20 in the complete-case analysis to 2.57 here: the 19 filled households fit the relationship perfectly because they were constructed from it. It also understates the spread of floor area. In addition, the naive standard error treats the filled values as measured, so it ignores both the missing residual variation and the uncertainty in the imputation model's coefficients. As a result, the analysis appears more precise than the data justify.

# Question 2(c): Analysis Comparison

| Method | n | Floor-area Coef | Naive SE | Difference |
|:-------|:--|:----------------|:---------|:-----------|
| Complete-Case | 61 | 2.203 | 0.323 | - |
| Mean Fill | 80 | 1.531 | 0.283 | -0.672 |
| Regression Fill | 80 | 2.568 | 0.282 | +0.365 |
Table 4: Floor Area coefficient from analysis model under each method

The same analysis model was fitted in each case. Mean fill lowers the floor area coefficient by 0.672 kWh per $,^2$ relative to the complete-case estimate, and regression fill raises it by 0.365. Both filled analyses use all 80 households and report smaller standard errors than the complete-case analysis.

**Why the larger sample and smaller standard errors are misleading:** The 19 added households do not contribute 19 new floor-area measurements since their areas were constructed, either as a single average or as predictions from the other variables. The model nevertheless treats them as real observations, so the standard error shrinks as if 80 areas had been measured. This naive standard error ignores the uncertainty about what the missing areas actually are, and therefore understates the true uncertainty. A smaller standard error is also of little value if the estimate it surrounds is biased. The two filling methods move the coefficient in opposite directions, by −0.67 and +0.36. Each of these shifts is larger than the complete-case standard error of 0.323, so the change caused by the choice of filling method is larger than the sampling uncertainty the analyses report. Mean fill weakens the relationship because the filled homes all share the same area while their consumption still varies. Regression fill strengthens it because the filled areas were predicted from consumption and so fit the relationship perfectly. Confidence intervals built on these standard errors would therefore be too narrow and centred on distorted values, giving a false impression of precision. Reliable inference requires a method that reflects the uncertainty in the missing values, such as multiple imputation with random draws, where the variation between imputed datasets is added to the standard error.

# Question 3(a): Multiple Imputations

Missing floor areas were imputed by predictive mean matching using the mice package, with 20 imputed datasets, 10 iterations, 5 donors and seed 440704. Monthly consumption and number of occupants were used as predictors of floor area and were not themselves imputed; home_id was excluded from the imputation. The analysis model `monthly_kwh ~ floor_area_m2 + occupants` was fitted to each of the 20 completed datasets and the results were pooled using Rubin's rules. The pooled equation is

$$\widehat{\text{monthly\_kwh}} = 117.42 + 2.23(\text{floor\_area\_m2}) + 44.50 (\text{occupants})$$

The pooled floor-area coefficient is 2.23 kWh per $m^2$ (SE = 0.29, 95% CI: 1.65 to 2.81). Holding the number of occupants fixed, each additional square metre of floor area is associated with an average increase of about 2.23 kWh in monthly consumption. This estimate is close to the complete-case estimate of 2.20, and lies between the mean-fill (1.53) and regression-fill (2.57) estimates.

**Why monthly consumption is included in the imputation model:** Monthly consumption is the outcome of the analysis model, but it must still be used to impute floor area, for two reasons. First, the imputations must preserve the relationship that the analysis sets out to estimate. If floor area were imputed without using consumption, the imputed areas would be unrelated to each household's actual consumption, beyond what occupants explain. Those 19 households would then show little association between area and consumption, and the pooled coefficient would be biased towards zero, which is similar to what happened with mean fill. Including monthly consumption ensures that homes using more electricity receive appropriately larger imputed areas. Second, consumption is the strongest available predictor of floor area ($R^2$ = 0.86 in the imputation model), and multiple imputation is only valid under MAR if the variables that missingness may depend on are in the imputation model. If missingness depends on consumption, leaving it out would bias the imputations. Including the outcome does not artificially inflate the relationship, because predictive mean matching draws real observed areas from donors and the variation between imputations is carried into the pooled standard error.

# Question 3(b): Imputation Diagnostics

No logged events were recorded by mice (`imp$loggedEvents` is `NULL`), meaning no variables were removed or altered during imputation because of collinearity or other numerical problems.

```{r, echo = FALSE}
#| fig-width: 8
#| fig-height: 3.5
plot(imp, "floor_area_m2", layout = c(2, 1))
```
Figure 3: Trace Plot

Figure 3 shows the trace plots of the mean and standard deviation of the imputed floor areas across the 10 iterations for each of the 20 chains. The chains are intertwined and show no upward or downward trend, indicating that the algorithm converged. 

```{r, echo = FALSE}
densityplot(imp, ~floor_area_m2)
```
Figure 4: Density Plot

The imputed distributions cover a similar range to the recorded distribution but are shifted towards larger areas: the recorded distribution peaks at around 95 m², whereas most imputed distributions place more weight between about 100 and 150 m² and less below 75 m². This is consistent with the higher consumption of households with a missing area. The imputed curves also vary noticeably from one dataset to another, reflecting the uncertainty about the 19 missing values.

```{r, echo = FALSE}
stripplot(imp, floor_area_m2 ~ .imp, pch = 20)
```
Figure 5: Strip Plot

The strip plot shows the recorded data (column 1) and the 20 imputed datasets (columns 2–21), with recorded areas in blue and imputed areas in red. Every imputed value coincides with a recorded value, as expected from predictive mean matching, and the imputed values are spread across the range from about 40 to 165 m² rather than clustered at a single value. The imputed values differ between datasets, showing that each imputation draws different plausible donors.

Table 5: Recorded and imputed floor areas in Completed dataset 1

| Floor area | n |	Mean (m²) |	Range (m²) |
|:-----------|:--|:-----------|:-----------|
| Recorded |	61 |	103.23 |	40.0–165.4 |
| Imputed |	19 |	111.42 |	54.7–156.6 |

In completed dataset 1, the 19 imputed areas have a mean of 111.42 m², about 8 m² higher than the recorded mean of 103.23 m². This is consistent with the higher average consumption of households with a missing area (548.1 vs 491.6 kWh), since consumption is the main predictor of floor area in the imputation model. All 61 recorded floor areas are identical to the original data, all 19 imputed values lie within the observed donor range of 40.0 to 165.4 m², and no missing values remain in monthly_kwh, floor_area_m2 or occupants.

**What these checks can and cannot establish:** These checks confirm that the imputation worked as intended. Recorded values were not overwritten, every missing area was filled, the imputed values are plausible and fall within the range of real homes as predictive mean matching requires, and the algorithm converged without numerical problems. The density and strip plots show that the imputed areas are consistent with the observed data, given the imputation model. However, the checks cannot show that the imputed values are correct, because the true floor areas of the 19 households are unknown. They also cannot confirm the missing-at-random assumption. If missingness depended on the unrecorded areas themselves, the imputations could look reasonable in every diagnostic and still be systematically biased. The difference between recorded and imputed distributions is also ambiguous: it may reflect real differences between the two groups of homes or a misspecified imputation model, and the plots cannot distinguish between these. Finally, diagnostics for one completed dataset say nothing about the validity of the pooled results on their own; that depends on the imputation model being appropriate and the MAR assumption holding.

# Question 3(c): Rubin's Rules

For each of the 20 fitted models, the floor-area estimate Q_j and its estimated variance U_j (the squared standard error) were extracted and combined using Rubin's rules (Table 6).

Table 6. Rubin's rules for the floor-area coefficient (m = 20)

| Quantity | Value |
|:---------|:------|
Pooled estimate, Q̄ |	2.2327 |
| Within-imputation variance, Ū |	0.07672 |
| Between-imputation variance, B |	0.00752 |
| Total variance, T = Ū + (1 + 1/20)B	| 0.08462 |
| Pooled SE, √T |	0.2909 |

All four quantities agree with those reported by `mice::pool()`, and the pooled standard error of 0.2909 matches the value from `summary(pool())`.

Comparing √Ū with √T. The standard error based only on within-imputation variance is √Ū = 0.2770, compared with the pooled standard error √T = 0.2909. Including the between-imputation variance increases the standard error by 0.0139, or 5.0%, and accounts for 9.3% of the total variance.

**Uncertainty missed if B were ignored:** Ū is the average of the variances reported by each fitted model, and each of those treats its completed dataset as if every floor area had been measured. Ū therefore reflects only ordinary sampling uncertainty. B measures how much the floor-area estimate changes across the 20 imputed datasets. Those changes arise only because the 19 missing areas are unknown and each imputation fills them with different plausible values, so B captures the uncertainty caused by the missing data. Ignoring B would report a standard error of 0.277 instead of 0.291, giving a confidence interval that is too narrow and overstating how precisely the floor-area effect is known. Here the understatement is modest, because only one variable is incomplete and consumption predicts floor area well, so the imputations vary relatively little between datasets. With more missing data or weaker predictors, B would be larger and ignoring it would matter more. The single-imputation analyses earlier made exactly this error: their naive standard errors (0.283 for mean fill and 0.282 for regression fill) are close to √Ū, because one completed dataset can show only within-imputation variance and has no way of measuring B.

# Question 3(d): Sensitivity Scenario

To test how sensitive the results are to the missing-at-random assumption, 10 $m^2$ was added to every originally missing floor area in each of the 20 completed datasets. Recorded areas, consumption and occupants were left unchanged. The analysis model was refitted to each adjusted dataset and the 20 fits were pooled (Table 7).

Table 7: Floor-area coefficient under the original MI and the +10 m² adjustment

| Analysis | 	Estimate |	Pooled SE	| 95% CI |
|:---------|:----------|:-----------|:-------|
| Original MI	| 2.233	| 0.291	| 1.652 to 2.814 |
| δ = +10 m² |	2.124 | 	0.289 |	1.547 to 2.701 |

Under the adjustment, the floor-area coefficient is 2.124 kWh per $m^2$ (SE = 0.289, 95% CI 1.547 to 2.701). This is 0.109 lower than the original MI estimate, a change of −4.86%. The slope remains positive, and the 95% interval stays well above zero, so the conclusion that larger homes use more electricity, holding occupants fixed, is unchanged.

The coefficient decreases because the adjustment makes the 19 homes with a missing area 10 m² larger without changing their consumption. Those homes then use slightly less electricity than their larger size would predict, which weakens the estimated relationship a little. The change of 0.11 is well within the pooled standard error of about 0.29, so a departure of this size has little effect on the conclusion.

This analysis is an assumption stress test, not proof of MNAR. The +10 $m^2$ shift is a hypothetical MNAR scenario chosen to see whether the conclusion depends on the MAR assumption. The observed data cannot show whether such a shift actually exists, because the true areas of the 19 homes are unknown. The result shows only that, under this particular MNAR departure, the floor-area slope remains positive with an interval excluding zero, so the conclusion is robust to it.