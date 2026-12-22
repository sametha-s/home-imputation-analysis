# ---- STS4407 Tutorial 4 ----------------------------------------------------------------------------------
# Name: Sametha Sivalingam
# Matrix No: SA00280
# ---------------------------------------------------------------------------------------------------------

# ----- Household Electricity Study -----------------------------------------------------------------------
# Missing Data and Imputation
# Investigate the association between floor area and consumption while adjusting for occupants

# --- Dataset:
# Monthly electricity consumption, floor area and occupants for 80 households.
# Floor are not recorded for some households
# Consumption and occupants are available for all

# --- Variables:
# home_id : Household identifier (H001 - H080)
# floor_area_m2 : Floor area in square metres; blanks are missing values
# monthly_kwh : Monthly electricity consumption in kWh
# occupants : Number of occupants in the household

# --- m1 and working rules
# monthly_kwh ~ floor_area_m2 + occupants as the analysis m1

# ----- Required Packages ----------------------------------------------------------------------------------
# install.packages("mice")
# install.packages("naniar")
# install.packages("dplyr")
# install.packages("ggplot2")
library(mice)
library(naniar)
library(dplyr)
library(ggplot2)

# ----- Question 1(a) --------------------------------------------------------------------------------------

raw_df <- read.csv("data/STS4407_Tutorial4_Housing.csv")

# -- total households
length(unique(raw_df$home_id))
nrow(raw_df)
# 80 unique home ID's
# total = 80 households

# -- missing values
colSums(is.na(raw_df))
# 19 missing values from floor_area_m2

# -- percentage of missing values
missing_summary <- data.frame(
  Variable = names(raw_df),
  Missing_Count = colSums(is.na(raw_df)),
  Missing_Percentage = colMeans(is.na(raw_df)) * 100,
  check.names = FALSE
)

missing_summary$Missing_Percentage <- round(
  missing_summary$Missing_Percentage, 2)

print(missing_summary)
# floor_area_m2: 23.75% missing
# rest: 0%

# -- Complete Cases
model_vars <- c(
  "monthly_kwh",
  "floor_area_m2",
  "occupants"
)

complete_cases_count <- sum(
  complete.cases(raw_df[, model_vars])
)

complete_cases_count
# 61 complete cases

# -- missing data patterns

# missing data map
vis_miss(raw_df)

md.pattern(raw_df[, model_vars])

# missing data table
missing_table <- raw_df %>%
  mutate(
    across(everything(), ~ ifelse(is.na(.), "Missing", "Present"))
  ) %>%
  count(across(everything()), name = "Frequency")

View(missing_table)



# ---------------------------------------------------------------------------------------------------------

# ----- Question 1(b) --------------------------------------------------------------------------------------

# create an indicator for missing floor area
missing_floor_ind <- raw_df %>%
  mutate(
    Missing = ifelse(
      is.na(floor_area_m2),
      "Yes",
      "No"
    )
  )

View(missing_floor_ind)

# For recorded-area and missing-area groups, report n, mean monthly_kwh and mean occupants

recorded_area <- raw_df[!is.na(raw_df$floor_area_m2), ]

summary_recorded_area <- data.frame(
  "Number of Observations" = nrow(recorded_area),
  "Mean Monthly kWh" = mean(recorded_area$monthly_kwh),
  "Mean Occupants" = mean(recorded_area$occupants),
  check.names = FALSE
)

View(summary_recorded_area)

missing_area <- raw_df[is.na(raw_df$floor_area_m2), ]
View(missing_area)

summary_missing_area <- data.frame(
  "Number of Observations" = nrow(missing_area),
  "Mean Monthly kWh" = mean(missing_area$monthly_kwh),
  "Mean Occupants" = mean(missing_area$occupants),
  check.names = FALSE
)

View(summary_missing_area)

group_summary <- missing_floor_ind %>%
  group_by(Missing) %>%
  summarise(
    n = n(),
    mean_monthly_kwh = round(mean(monthly_kwh), 2),
    mean_occupants   = round(mean(occupants), 2)
  )

View(group_summary)



# ----- Question 1(c) --------------------------------------------------------------------------------------

# Fit m1 using complete cases
complete_cases_df <- raw_df[
  complete.cases(raw_df[ ,model_vars]),
]

View(complete_cases_df)

complete_case_model <- lm(monthly_kwh ~ floor_area_m2 + occupants, data = complete_cases_df)

nobs(complete_case_model) # 61 observations

# -- Fitted Equation
summary(complete_case_model)
# Monthly kWh = 114.31 + 2.20(Floor Area) + 45.94(Occupants)

coef(complete_case_model)
# Floor-Area Coefficient = 2.2032
# Standard error = 0.3231

confint(complete_case_model)
# 95% CI floor_area_m2 : (1.556415, 2.850052)


# ----- Question 2(a) ------------------------------------------------------------------------------------
df_mean_fill <- raw_df

miss <- is.na(raw_df$floor_area_m2)
mu_obs <- mean(raw_df$floor_area_m2, na.rm = TRUE)
n_fill <- sum(miss)

# -- Fill only missing area with recorded mean area
df_mean_fill$floor_area_m2[miss] <- mu_obs 

# -- Report
# Report recorded area mean
cat(sprintf("Recorded-area mean: %.4f\n", mu_obs))

# Number filled
cat(sprintf("Values Filled: %d\n", n_fill))

# Standard deviation before-after
sd_before <- sd(raw_df$floor_area_m2, na.rm = TRUE)
sd_after <- sd(df_mean_fill$floor_area_m2)

cat(sprintf("Standard Deviation before fill: %.4f\n", sd_before),
  sprintf("Standard Deviation after fill: %.4f\n", sd_after))

# -- Confirm that the observed mean is preserved
mean_after <- mean(df_mean_fill$floor_area_m2)
cat(sprintf("Mean after fill: %.4f\n", mean_after))
cat("Observed mean preserved:", isTRUE(all.equal(mean_after, mu_obs)), "\n")
stopifnot(isTRUE(all.equal(mean_after, mu_obs)))

# -- Fit the analysis model 
model_mean_fill <- lm(monthly_kwh ~ floor_area_m2 + occupants, data = df_mean_fill)

# Floor Area Coefficient: 1.531157
cat(sprintf("Floor-Area Coefficient: %.4f", coef(model_mean_fill)["floor_area_m2"]))

# Floor Area Standard Error: 0.2829
area_mean_se <- summary(model_mean_fill)$coefficients["floor_area_m2", "Std. Error"]
cat(sprintf("Floor Area Naive Standard Error: %.4f\n", area_mean_se))

# ----- Question 2(b) ------------------------------------------------------------------------------------

# -- Imputation Model
imp_model <- lm(floor_area_m2 ~ monthly_kwh + occupants, data = complete_cases_df)

summary(imp_model)

b <- coef(imp_model)

# Fitted Imputation Model
cat(sprintf(
  "floor_area_m2_hat = %.4f + %.4f * monthly_kwh + %.4f * occupants\n", b[1], b[2], b[3]))

# -- Use imp model to fill only missing areas
df_reg_imp <- raw_df

pred <- predict(imp_model, newdata = raw_df[miss, ])
df_reg_imp$floor_area_m2[miss] <- pred

# -- list first five filled home IDs and areas in original row order
filled_reg <- df_reg_imp[miss, c("home_id", "floor_area_m2")]
head(filled_reg, 5) # H003, H011, H020, H023, H025

# -- fit analysis model
model_reg_imp <- lm(monthly_kwh ~ floor_area_m2 + occupants, data = df_reg_imp)

# -- report its area coef and std error
cf <- coef(model_reg_imp)
area_reg_se <- summary(model_reg_imp)$coefficients["floor_area_m2", "Std. Error"]

cat(sprintf("Floor-Area Coefficient: %.4f\n", coef(model_reg_imp)["floor_area_m2"]), 
  sprintf("Floor Area Naive Standard Error: %.4f\n", area_reg_se))
# Fitted Model:
cat("Fitted Model: \n", 
  sprintf("monthly_kwh = %.4f + (%.4f * floor_area_m2) + (%.4f * occupants)", cf[1], cf[2], cf[3]))

# Predicted area for every household (recorded and imputed)
df_reg_imp$predicted_area <- predict(imp_model, newdata = df_reg_imp)
df_reg_imp$imputed <- miss

plot(df_reg_imp$predicted_area, df_reg_imp$floor_area_m2,
    col = ifelse(df_reg_imp$imputed, "red", "grey40"),
    pch = ifelse(df_reg_imp$imputed, 17, 16),
    xlab = "Predicted floor area from imputation model (m²)",
    ylab = "Floor area used in analysis (m²)",
    main = "Recorded vs regression-imputed floor areas")
abline(0, 1, lty = 2)
legend("topleft", legend = c("Recorded", "Imputed"),
      col = c("grey40", "red"), pch = c(16, 17), bty = "n")

# ----- Question 2(c) -------------------------------------------------------------------------------------

# -- Complete Case Table
complete_floor_se <- summary(complete_case_model)$coefficients["floor_area_m2", "Std. Error"]

complete_analysis_table <- data.frame(
  "Number of Observations" = nobs(complete_case_model),
  "Floor_Area Coefficient" = coef(complete_case_model)[2],
  "Floor_Area Standard Error" = complete_floor_se,

  check.names = FALSE
)

complete_analysis_table

# -- Mean Fill Table
mean_fill_table <- data.frame(
  "Number of observations" = nobs(model_mean_fill),
  "Floor_Area Coefficient" = coef(model_mean_fill)[2],
  "Floor_Area Standard Error" = area_mean_se,
  check.names = FALSE
)

mean_fill_table

# -- Regression Fill Table
reg_area_se <- summary(model_reg_imp)$coefficients["floor_area_m2", "Std. Error"]

reg_fill_table <- data.frame(
  "Number of Observations" = nobs(model_reg_imp),
  "Floor_Area Coefficient" = cf[2],
  "Floor_Area Standard Error" = reg_area_se,
  check.names = FALSE
)

reg_fill_table

# -- Calculate each filled-method coef minus complete case coef

coef_diff <- data.frame(
  "Mean Coef - Complete Coef" = 
    mean_fill_table$`Floor_Area Coefficient` - complete_analysis_table$`Floor_Area Coefficient`,
  "Reg Coef - Complete Coef" = 
  reg_fill_table$`Floor_Area Coefficient` - complete_analysis_table$`Floor_Area Coefficient`,
  check.names = FALSE
)

coef_diff

methods_table <- data.frame(
  Method = c("Complete-case", "Mean fill", "Regression fill"),
  n = c(nobs(complete_case_model), nobs(model_mean_fill), nobs(model_reg_imp)),
  Coefficient = c(coef(complete_case_model)["floor_area_m2"],
                  coef(model_mean_fill)["floor_area_m2"],
                  coef(model_reg_imp)["floor_area_m2"]),
  SE = c(complete_floor_se, area_mean_se, reg_area_se),
  row.names = NULL
)

methods_table$Difference_vs_CC <- methods_table$Coefficient - methods_table$Coefficient[1]
methods_table$Difference_vs_CC[1] <- NA   # not applicable for complete-case itself

methods_table[, 3:5] <- round(methods_table[, 3:5], 3)
methods_table

# ----- Question 3(a) -------------------------------------------------------------------------------------

# -- impute floor_area_m2 by predictive mean matching: m=20, maxit=10, donors=5, seed=440704

analysis <- raw_df[ , c("floor_area_m2", "monthly_kwh", "occupants")]

meth <- c(floor_area_m2 = "pmm", monthly_kwh ="" , occupants = "")

pred <- matrix(0, 3, 3, dimnames = list(names(analysis), names(analysis)))

pred["floor_area_m2", c("monthly_kwh","occupants")] <- 1

imp <- mice(
  analysis,
  m = 20,
  maxit = 10,
  method = meth,
  predictorMatrix = pred,
  donors = 5,
  seed = 440704,
  printFlag = FALSE)

# -- fit analysis model in all 20 datasets
mice_analysis_model <- with(
  imp, 
  lm(monthly_kwh ~ floor_area_m2 + occupants)
)


# -- report the pooled equation and floor-area estimate, pooled std error and 95% confint
mice_pooled_results <- pool(mice_analysis_model)
pooled_summary <- summary(mice_pooled_results, conf.int = TRUE)

pool_int_coef <- pooled_summary$estimate[pooled_summary$term == "(Intercept)"]
pool_area_coef <- pooled_summary$estimate[pooled_summary$term == "floor_area_m2"]
pool_occ_coef <- pooled_summary$estimate[pooled_summary$term == "occupants"]

pool_area_se <- pooled_summary$std.error[pooled_summary$term == "floor_area_m2"]
pool_area_conf_low <- pooled_summary$conf.low[pooled_summary$term == "floor_area_m2"]
pool_area_conf_high <- pooled_summary$conf.high[pooled_summary$term == "floor_area_m2"]

# Pooled Report
cat("------Pooled Summary Report-----------------------------------------------------------------", 
  "\n", "\n",
  "Pooled Equation: \n", sprintf("monthly_kwh = %.4f + (%.4f * floor_area_m2) + (%.4f * occupants)", 
    pool_int_coef, pool_area_coef, pool_occ_coef), 
  "\n", "\n",
  sprintf("Floor_Area Pooled Coefficient %.4f", pool_area_coef), "\n",
  sprintf("Floor_Area Pooled Standard Error: %.4f", pool_area_se), "\n",
  sprintf("Floor_Area 95%% CI: %.4f - %.4f", pool_area_conf_low, pool_area_conf_high),
  "\n", "-----------------------------------------------------------------------------------------"
)


# TODO explain why consumption is included in the imp model

# ----- Question 3(b) ---------------------------------------------------------------------------------------

# -- inspect floor-area chain trace
plot(imp)

# -- recorded vs imputed distribution
densityplot(imp, ~floor_area_m2)

# logged events
imp$loggedEvents # mice logged no problems while imputing

# for completed dataset 1, report n, mean and range for recorded and imputed areas separately

comp_1 <- complete(imp, 1) # completed dataset 1
imputed_flag <- imp$where[, "floor_area_m2"] # TRUE = was missing (so imputed)

comp_1_farea <- comp_1$floor_area_m2

summ <- function(x) {
  n <- length(x)
  avg <- mean(x)
  low <- min(x)
  high <- max(x)

  result <- c(
    n = n,
    mean = avg,
    low = low,
    high = high
  )

  return(result)
}

rbind(
  recorded = summ(comp_1_farea[!imputed_flag]),
  imputed = summ(comp_1_farea[imputed_flag])
)

# -- check that recorded cells are unchanged

rec_original <- raw_df$floor_area_m2[!imputed_flag]
rec_complete <- comp_1$floor_area_m2[!imputed_flag]

identical(rec_original, rec_complete) # TRUE
cat("Recorded areas unchanged:", identical(rec_original, rec_complete), "\n")

# -- check that completed areas are within the observed donor range and no missing analysis value remains
obs_min <- min(rec_original)
obs_max <- max(rec_original)
imp_vals <- comp_1$floor_area_m2[imputed_flag]

in_range <- imp_vals >= obs_min & imp_vals <= obs_max
cat("Observed (donor) range:", obs_min, "to", obs_max, "\n")
cat("Imputed values inside range:", sum(in_range), "of", length(imp_vals), "\n")
all(in_range) # TRUE

# -- Check no missing analysis value remains

na_counts <- colSums(is.na(comp_1[, model_vars]))
print(na_counts)
all(na_counts == 0) # TRUE

# -- diagnostic plots
p1 <- plot(imp, c("floor_area_m2")) 
p2 <- densityplot(imp, ~ floor_area_m2)
p3 <- stripplot(imp, floor_area_m2 ~ .imp, pch = 20)

# Arrange the plots: split = c(column, row, total columns, total rows)
print(p1, split = c(1, 1, 2, 1), more = TRUE)
print(p2, split = c(2, 1, 2, 1), more = FALSE)
print(p3, newpage = TRUE)

# -- describe what these checks can and cannot establish

# These checks confirm that the imputation worked mechanically as intended. The recorded floor areas are identical before and after
# imputation, so no observed data was overwritten. Every imputed area falls within the observed range and matches a real recorded
# value, which is what predictive mean matching should produce. No analysis variable has missing values left in the completed dataset.
# The trace plots show whether the imputation chains mixed well and stopped drifting, which indicates the algorithm converged. The 
# density and strip plots show whether the imputed areas are plausible next to the observed one, without unusual clustering or extreme
# values.

# These checks cannot show that the imputed values are correct, because the true floor areas of the homes with missing data are unknown
# and there is nothing to compare them against. They also cannot confirm the missing-at-random assumption, which says that whether an
# area is missing depends only on variables observed in the data. If missingness depended on the unrecorded area itself, for example if
# owners of very large homes wre less likely to report it, the imputations could look reasonable in every plot and still be 
# systematically biased. Any difference between the observed and imputed distributions is also ambiguous as it could reflect real
# differences between the two groups of homes, or a poorly specified imputation model, and the plots cannot tell these apart. Finally,
# checks on one completed dataset do not show that the analysis results are valid. That requires fitting the analysis model to all imputed
# datasets and pooling the estimates, so the standard errors reflect the uncertainty from the missing data.

# ----- Question 3(c) ---------------------------------------------------------------------------------------------------------------

# -- extract the floor area estimate Q_j and its estimated variance U_j from each of the 20 fitted models

# Rubin's rules
# mice_analysis_model
m <- length(mice_analysis_model$analyses) # 20

Q <- numeric(m)
U <- numeric(m)

for (j in seq_len(m)) {
  model_j <- mice_analysis_model$analyses[[j]]
  Q[j] <- coef(model_j)["floor_area_m2"]
  U[j] <- vcov(model_j)["floor_area_m2", "floor_area_m2"] # = SE ^ 2
}


# -- calculate Qbar = mean(Q_j), Ubar = mean(U_j), B = sample var(Q_j), T = Ubar + (1+1/20)B and pooled_SE = sqrt(T)

Qbar <- mean(Q)
Ubar <- mean(U)

B <- var(Q)
T <- Ubar + (1 + 1/m) * B

pooled_SE <- sqrt(T)

cat(sprintf("Qbar = %.6f\nUbar = %.6f\nB    = %.6f\nT    = %.6f\nPooled SE = %.6f\n",
            Qbar, Ubar, B, T, pooled_SE))


# -- verify agreement with mice::pool()
p_row <- mice_pooled_results$pooled[mice_pooled_results$pooled$term == "floor_area_m2", ] 
print(p_row[, c("estimate", "ubar", "b", "t")])

stopifnot(
  isTRUE(all.equal(Qbar, p_row$estimate)),
  isTRUE(all.equal(Ubar, p_row$ubar)),
  isTRUE(all.equal(B,    p_row$b)),
  isTRUE(all.equal(T,    p_row$t))
)
cat("Hand calculation agrees with mice::pool()\n")

# Pooled SE as reported by summary()
summary(mice_pooled_results)[summary(mice_pooled_results)$term == "floor_area_m2", c("estimate", "std.error")]



# -- compare sqrt(Ubar) with sqrt(T) and quantify the difference

se_within <- sqrt(Ubar)
se_total <- sqrt(T)

cat(sprintf("SE ignoring B [sqrt(Ubar)] : %.6f", se_within), "\n",
  sprintf("Pooled SE (sqrt(T)) : %.6f", se_total), "\n",
  sprintf("Absolute Difference : %.6f", se_total - se_within), "\n",
  sprintf("SE increase from B : %.1f%%", 100 * (se_total / se_within - 1)), "\n",
  sprintf("Share of T due to missing data : %.1f%%", 100 * (1 + 1/m)* B / T))

# -- explain the missing uncertainty if B were ignored

# The within-imputation variance, Ubar, is the average of the variances that each fitted model reports. Each of those variances is 
# calculated as if the completed dataset were fully observed, so Ubar only reflects ordinary sampling uncertainty: the uncertainty 
# you would have even with no missing data. The between-imputation variance, B, measures how much the floor-area estimate changes 
# from one completed dataset to another. Those differences arise only because the missing areas are unknown and each imputation fills
# them with different plausible values, so B captures the extra uncertainty caused by the missing data. The factor (1 + 1/m) adds 
# a small correction because the estimate is based on a finite number of imputations rather than infinitely many.

# If B were ignored and sqrt(Ubar) were reported as the standard error, the analysis would treat the imputed areas as if they had
# been measured. The standard error would be too small by the difference shown above. Confidence intervals would be too narrow,
# p-values too small, and the evidence for an effect of floor area would look stronger than the data justify. The size of this 
# understatement grows with the amount of missing data and with how much the imputations disagree. The percentage increase from 
# sqrt(Ubar) to sqrt(T), together with lambda, shows how much of the uncertainty about the floor-area coefficient comes from the 
# missing values in this dataset.


# ----- Question 3(d) --------------------------------------------------------------------------------------------------------------

# -- for each of the same 20 completed datasets, add 10 square metres to originally missing 
# -- floor areas only

fits_d10 <- vector("list", m)

for (j in seq_len(m)) {
  d <- complete(imp, j)
  d_orig <- d


  d$floor_area_m2[imputed_flag] <- d$floor_area_m2[imputed_flag] + 10

  # Checks: only imputed areas changed
  stopifnot(
    identical(d$floor_area_m2[!imputed_flag], d_orig$floor_area_m2[!imputed_flag]),
    identical(d$monthly_kwh, d_orig$monthly_kwh),
    identical(d$occupants,   d_orig$occupants),
    isTRUE(all.equal(d$floor_area_m2[imputed_flag] - d_orig$floor_area_m2[imputed_flag],
                    rep(10, sum(imputed_flag))))
  )

  fits_d10[[j]] <- lm(monthly_kwh ~ floor_area_m2 + occupants, data = d)
}

pooled_d10 <- pool(as.mira(fits_d10))

# -- Results

get_area <- function(pooled) {
  s <- summary(pooled, conf.int = TRUE)
  s[s$term == "floor_area_m2", c("estimate", "std.error", "conf.low", "conf.high")]
}

orig <- get_area(pool(mice_analysis_model))
d10 <- get_area(pooled_d10)

print(rbind(original_MI = orig, delta10 = d10))

# -- Change in coefficient
diff_coef <- d10$estimate - orig$estimate
pct_diff <- 100 * diff_coef / abs(orig$estimate)

cat(sprintf(
  "delta10 - original MI coefficient : %.6f\n", diff_coef
),
sprintf(
  "Percentage Change: %.2f%%\n", pct_diff
))

# -- Direction and interval 
same_direction <- sign(d10$estimate) == sign(orig$estimate)
includes_zero <- d10$conf.low <= 0 & d10$conf.high >= 0

cat(
  sprintf(
    "Slope direction unchanged: %s\n", same_direction
  ),
  sprintf(
    "delta10 95%% interval includes zero: %s\n", includes_zero
  )
)

# This analysis is a delta-adjustment sensitivity analysis. The original multiple imputation assumes the floor areas are missing 
# at random, meaning homes with missing areas are similar to recorded homes that have the same consumption and number of occupants. 
# Adding 10 square metres to every imputed area represents a specific departure from that assumption: homes with unrecorded areas are,
#  on average, 10 square metres larger than the imputation model predicts. Comparing the pooled area coefficient, its standard error 
# and its 95% interval under this shift with the original MI results shows how sensitive the conclusion about floor area is to that 
# assumption.

# If the slope keeps the same direction and its interval stays on the same side of zero, the substantive conclusion is robust to 
# this level of departure. If the slope changes sign, or the interval moves to include zero, the conclusion depends on the 
# missing-at-random assumption and should be reported with that caveat. In either case, the result does not show that the data are 
# missing not at random. The observed data cannot tell apart missing at random and a shift of this size. The test only shows what 
# the conclusion would be if such a shift were true, so it is worth repeating with several delta values (for example −10, +5 and +20) 
# to find how large a departure would be needed to change the conclusion.