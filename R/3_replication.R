# ==================================================
# 03 - Replication of Table 1
# ==================================================

# 1. Pooled OLS - No controls

model_1 <- feols(
  final_price_timing ~ z_w01_p_liq_c,
  data = analysis_data,
  vcov = ~survey_id
)

# Display regression results
summary(model_1)

# 2. Pooled OLS - Survey controls

model_2 <- feols(
  final_price_timing ~ z_w01_p_liq_c +
    day1 +
    student_present +
    is_year_2019,
  data = analysis_data,
  vcov = ~survey_id
)

summary(model_2)

# 3. Firm fixed effects , Survey controls

model_3 <- feols(
  final_price_timing ~ z_w01_p_liq_c +
    day1 +
    student_present +
    is_year_2019 | survey_id,
  data = analysis_data,
  vcov = ~survey_id
)

summary(model_3)


# Compare regression specifications

etable(model_1, model_2, model_3)

# 4. Firm fixed effects - Full specification

model_4 <- feols(
  final_price_timing ~
    z_w01_p_liq_c +
    
    # Survey controls
    day1 +
    student_present +
    is_year_2019 +
    
    # Financial portfolio
    garment_primary_inc +
    objective_bread_winner +
    binary_wage_earners_ratio +
    w01_hh_inc_c +
    objective_bread_winner_missing +
    w01_hh_inc_c_missing +
    
    # Business success
    orders_last7days +
    w01_mckenzie_profits +
    orders_last7days_missing +
    w01_mckenzie_profits_missing +
    
    # Opportunity costs
    orders_possible7days +
    w01_profits_next_week +
    orders_possible7days_missing +
    
    # Production costs
    w01_total_expenses_last7 +
    w01_total_expenses_last7_missing +
    
    # Price expectations
    price_others +
    price_others_missing +
    
    # Garment quality
    grading_quality |
    
    # Firm fixed effects
    survey_id,
  
  data = analysis_data,
  vcov = ~survey_id
)

summary(model_4)

#  Display replication results--------------------------------------------------

etable(
  model_1,
  model_2,
  model_3,
  model_4,
  keep = "z_w01_p_liq_c",
  digits = 3
)

#  Export replication results---------------------------------------------------

models <- list(model_1, model_2, model_3, model_4)

replication_results <- data.frame(
  Model = 1:4,
  
  Coefficient = sapply(models, function(m)
    unname(coef(m)["z_w01_p_liq_c"])),
  
  Std_Error = sapply(models, function(m)
    unname(se(m)["z_w01_p_liq_c"])),
  
  Observations = sapply(models, nobs)
)

write.csv(
  replication_results,
  "output/table1_finalprice.csv",
  row.names = FALSE
)


# Export regression table

etable(
  model_1, model_2, model_3, model_4,
  
  keep_raw = "z_w01_p_liq_c",
  
  dict = c(
    z_w01_p_liq_c = "Household liquidity (z-score)",
    final_price_timing = "Final negotiated price",
    survey_id = "Firm"
  ),
  
  extralines = list(
    "Survey controls" = c("No", "Yes", "Yes", "Yes"),
    "Time-varying controls" = c("No", "No", "No", "Yes")
  ),
  
  title = "Replication of Table 1: Final Price",
  label = "tab:replication",
  
  signif.code = c(
    "***" = 0.001,
    "**" = 0.01,
    "*" = 0.05
  ),
  
  digits = 3,
  fitstat = ~ n,
  tex = TRUE,
  file = "output/main_results.tex",
  replace = TRUE
)
