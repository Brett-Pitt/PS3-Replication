# ==================================================
# 02 - Data Cleaning
# ==================================================

# Combine 2018 and 2019 datasets -----------------------------------------------

panel <- bind_rows(data_2018, data_2019) %>%
  arrange(survey_id, year)

# Inspect combined dataset
dim(panel)
table(panel$year)
n_distinct(panel$survey_id)

# Check for duplicate firm-year observations
sum(duplicated(panel[c("survey_id", "year")]))


# Identify firms existing, surveyed and delivering -----------------------------
# garments in both years

panel <- panel %>%
  group_by(survey_id) %>%
  mutate(
    existence_total = n(),
    existence_both_years = existence_total == 2,
    
    surveyed_total = sum(surveyed, na.rm = TRUE),
    surveyed_both_years = surveyed_total == 2,
    
    delivered_total = sum(delivered_garment, na.rm = TRUE),
    delivered_both_years = delivered_total == 2
  ) %>%
  ungroup() %>%
  filter(existence_both_years)

# Check remaining observations
dim(panel)
n_distinct(panel$survey_id)

table(panel$surveyed_both_years,
      panel$delivered_both_years)

#  Identify missing values and construct final sample ------------------------

panel <- panel %>%
  group_by(survey_id) %>%
  mutate(
    missing_var = is.na(final_price_timing) |
      is.na(z_w01_p_liq_c),
    
    missing_total = sum(missing_var),
    
    final_sample = surveyed_both_years &
      delivered_both_years &
      missing_total == 0
  ) %>%
  ungroup()

# Extract final estimation sample
analysis_data <- panel %>%
  filter(final_sample)

# Check final sample
dim(analysis_data)
n_distinct(analysis_data$survey_id)
table(analysis_data$year)


#  Descriptive statistics of key variables -------------------------------------

summary(analysis_data$final_price_timing)
summary(analysis_data$p_liq_c)
summary(analysis_data$w01_p_liq_c)
summary(analysis_data$z_w01_p_liq_c)

mean(analysis_data$final_price_timing)

mean(analysis_data$z_w01_p_liq_c)
sd(analysis_data$z_w01_p_liq_c)


# Construct year indicator (modell 2-3)-----------------------------------------

analysis_data <- analysis_data %>%
  mutate(is_year_2019 = as.integer(year == 2019))

# Generate additional control variables (model4)--------------------------------

panel <- panel %>%
  mutate(
    price_others = if_else(year == 2018, pr_a, pr_others),
    
    price_others = if_else(
      price_others < 0,
      NA_real_,
      price_others
    ),
    
    binary_wage_earners_ratio =
      as.integer(is.na(wage_earners_ratio) |
                   wage_earners_ratio > 0)
  )
# Upper-tail winsorization..

winsor_upper <- function(x, p = 0.01) {
  
  observed <- sort(x[!is.na(x)])
  
  cutoff <- observed[
    length(observed) - floor(length(observed) * p)
  ]
  
  pmin(x, cutoff)
}

panel <- panel %>%
  mutate(
    w01_profits_next_week =
      winsor_upper(profits_next_week),
    
    w01_total_expenses_last7 =
      winsor_upper(total_expenses_last7)
  )
# Mean imputation and missing-value indicators

control_vars <- c(
  "garment_primary_inc",
  "objective_bread_winner",
  "w01_hh_inc_c",
  "orders_last7days",
  "w01_mckenzie_profits",
  "orders_possible7days",
  "w01_profits_next_week",
  "w01_total_expenses_last7",
  "price_others"
)

for (var in control_vars) {
  
  # Calculate mean within the final sample
  mean_value <- mean(
    panel[[var]][panel$final_sample],
    na.rm = TRUE
  )
  
  # Create missing-value indicator
  panel[[paste0(var, "_missing")]] <-
    as.integer(is.na(panel[[var]]))
  
  # Replace missing values with sample mean
  panel[[var]][is.na(panel[[var]])] <- mean_value
}

# Update final estimation sample

analysis_data <- panel %>%
  filter(final_sample) %>%
  mutate(
    is_year_2019 = as.integer(year == 2019)
  )


dim(analysis_data)
n_distinct(analysis_data$survey_id)

colSums(
  analysis_data[
    paste0(control_vars, "_missing")
  ]
)
