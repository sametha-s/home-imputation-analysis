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

# missing data table
missing_table <- raw_df %>%
  mutate(
    across(everything(), ~ ifelse(is.na(.), "Missing", "Present"))
  ) %>%
  count(across(everything()), name = "Frequency")

View(missing_table)

# ---------------------------------------------------------------------------------------------------------

# ----- Question 1(b) --------------------------------------------------------------------------------------

# TODO create an indicator for missing floor area
missing_floor_ind <- raw_df %>%
  mutate(
    Missing = ifelse(
      is.na(floor_area_m2),
      "Yes",
      "No"
    )
  )

View(missing_floor_ind)

# TODO For recorded-area and missing-area groups, report n, mean monthly_kwh and mean occupants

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

# TODO Describe observed differences

# TODO give one plausible MAR explanation conditional on the recorded variables

# TODO give one MNAR explanation involving unrecorded floor area

# TODO explain why these comparisons cannot prove either mechanism

# ----- Question 1(c) --------------------------------------------------------------------------------------

# Fit m1 using complete cases
complete_cases_df <- raw_df[
  complete.cases(raw_df[ ,model_vars]),
]

View(complete_cases_df)

complete_case_model <- lm(monthly_kwh ~ floor_area_m2 + occupants, data = complete_cases_df)

nobs(m1) # 61 observations

# -- Fitted Equation
summary(m1)
# Monthly kWh = 114.31 + 2.20(Floor Area) + 45.94(Occupants)

coef(m1)
# Floor-Area Coefficient = 2.2032
# Standard error = 0.3231

confint(m1)
# 95% CI floor_area_m2 : (1.556415, 2.850052)

# TODO interpret floor coef holding occupants fixed

# TODO identify a limitation of complete cases analysis if missingness depends on recorded consumption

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

cat(sprintf("Standard Deviation before fill: %.4f\n", sd_before))
cat(sprintf("Standard Deviation after fill: %.4f\n", sd_after))

# TODO Confirm that the observed mean is preserved

# -- Fit the analysis model 
model_mean_fill <- lm(monthly_kwh ~ floor_area_m2 + occupants, data = df_mean_fill)

# Floor Area Coefficient: 1.531157
cat(sprintf("Floor-Area Coefficient: %.4f", coef(model_mean_fill)[2]))

# Floor Area Standard Error: 0.2829
area_mean_se <- summary(model_mean_fill)$coefficients["floor_area_m2", "Std. Error"]
cat(sprintf("Floor Area Naive Standard Error: %.4f", area_mean_se))

# ----- Question 2(b) ------------------------------------------------------------------------------------

# -- Imputation Model
imp_model <- lm(floor_area_m2 ~ monthly_kwh + occupants, data = complete_cases_df)

summary(imp_model)

b <- coef(imp_model)

# Fitted Imputation Model
cat(sprintf("floor_area_m2_hat = %.4f + %.4f * monthly_kwh + %.4f * occupants\n", b[1], b[2], b[3]))

# -- Use imp model to fill only missing areas
df_reg_imp <- raw_df

pred <- predict(imp_model, newdata = raw_df[miss, ])
df_reg_imp$floor_area_m2[miss] <- pred

# -- list first five filled home IDs and areas in original row order
filled_reg <- df_reg_imp[miss, c("home_id", "floor_area_m2")]
head(filled_reg, 5) # H003, H011, H020, H023, H025


# -- fit analysis model
model_reg_imp <- lm(monthly_kwh ~ floor_area_m2 + occupants, data = df_reg_imp)


# TODO report its area coef and std error
c <- coef(model_reg_imp)

# Fitted Model:
cat("Fitted Model: \n", 
  sprintf("monthly_kwh = %.4f + (%.4f * floor_area_m2) + (%.4f * occupants)", c[1], c[2], c[3]))

# TODO explain the limitation of deterministic fills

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
  "Floor_Area Coefficient" = c[2],
  "Floor_Area Standard Error" = reg_area_se,
  check.names = FALSE
)

reg_fill_table

# TODO Calculate each filled-method coef minus complete case coef

coef_diff <- data.frame(
  "Mean Coef - Complete Coef" = 
    mean_fill_table$`Floor_Area Coefficient` - complete_analysis_table$`Floor_Area Coefficient`,
  "Reg Coef - Complete Coef" = 
  reg_fill_table$`Floor_Area Coefficient` - complete_analysis_table$`Floor_Area Coefficient`,
  check.names = FALSE
)

coef_diff

# TODO explain why a larger completed sample and a smaller naive std error do not establish reliable inference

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
imp$loggedEvents

# TODO for completed dataset 1, report n, mean and range for recorded and imputed areas separately
complete(imp, 1)

