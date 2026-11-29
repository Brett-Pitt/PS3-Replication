
# ==================================================
# 05 - Extension and Robustness Checks
# ==================================================

# 1. Sensitivity to outliers -----------------------

# Construct alternative liquidity measures

analysis_data <- analysis_data %>%
  mutate(
    liq_raw = p_liq_c,
    liq_w01 = w01_p_liq_c,
    liq_w05 = winsor_upper(p_liq_c, p = 0.05)
  )

# Standardize liquidity measures within the same sample

analysis_data <- analysis_data %>%
  mutate(
    z_liq_raw = as.numeric(scale(liq_raw)),
    z_liq_w01 = as.numeric(scale(liq_w01)),
    z_liq_w05 = as.numeric(scale(liq_w05))
  )

# Inspect alternative liquidity measures

summary(analysis_data$liq_raw)
summary(analysis_data$liq_w01)
summary(analysis_data$liq_w05)

# No winsorization

robust_raw <- update(
  model_4,
  . ~ . - z_w01_p_liq_c + z_liq_raw,
  data = analysis_data
)

# 1% winsorization

robust_w01 <- update(
  model_4,
  . ~ . - z_w01_p_liq_c + z_liq_w01,
  data = analysis_data
)

# 5% winsorization

robust_w05 <- update(
  model_4,
  . ~ . - z_w01_p_liq_c + z_liq_w05,
  data = analysis_data
)

# Compare results

etable(
  robust_raw,
  robust_w01,
  robust_w05,
  keep = "z_liq",
  digits = 3
)

# Comparable coefficients per 100 GHC

winsor_results <- data.frame(
  Winsorization = c("0%", "1%", "5%"),
  
  Coefficient = c(
    coef(robust_raw)["z_liq_raw"],
    coef(robust_w01)["z_liq_w01"],
    coef(robust_w05)["z_liq_w05"]
  ),
  
  Std_Error = c(
    se(robust_raw)["z_liq_raw"],
    se(robust_w01)["z_liq_w01"],
    se(robust_w05)["z_liq_w05"]
  ),
  
  Liquidity_SD = c(
    sd(analysis_data$liq_raw),
    sd(analysis_data$liq_w01),
    sd(analysis_data$liq_w05)
  ),
  
  Observations = c(
    nobs(robust_raw),
    nobs(robust_w01),
    nobs(robust_w05)
  )
)

winsor_results <- winsor_results %>%
  mutate(
    Effect_per_100_GHC = Coefficient / Liquidity_SD * 100,
    SE_per_100_GHC = Std_Error / Liquidity_SD * 100
  )

print(winsor_results)

write.csv(
  winsor_results,
  "output/robustness_winsorization.csv",
  row.names = FALSE
)


# 2. Alternative functional form -----------------------------------------------

# Log transformation of winsorized liquidity

analysis_data <- analysis_data %>%
  mutate(
    log_liq = log1p(w01_p_liq_c)
  )

# Estimate model with log liquidity

robust_log <- update(
  model_4,
  . ~ . - z_w01_p_liq_c + log_liq,
  data = analysis_data
)

summary(robust_log)

# Compare with original specification

etable(
  model_4,
  robust_log,
  keep = "z_w01_p_liq_c|log_liq",
  digits = 3
)


# 3. Heterogeneous effects -----------------------------------------------------

# Calculate median liquidity in 2018

median_liq_2018 <- median(
  analysis_data$p_liq_c[analysis_data$year == 2018],
  na.rm = TRUE
)

print(median_liq_2018)

# Define groups based on initial liquidity

analysis_data <- analysis_data %>%
  group_by(survey_id) %>%
  mutate(
    initial_liquidity = p_liq_c[year == 2018][1],
    
    low_liquidity = as.integer(
      initial_liquidity <= median_liq_2018
    )
  ) %>%
  ungroup()

# Check group sizes

table(
  analysis_data$low_liquidity,
  analysis_data$year
)

# Estimate heterogeneous liquidity coefficients

robust_interaction <- update(
  model_4,
  . ~ . + z_w01_p_liq_c:low_liquidity,
  data = analysis_data
)

summary(robust_interaction)

# Display relevant coefficients

etable(
  model_4,
  robust_interaction,
  keep = "z_w01_p_liq_c",
  digits = 3
)

# Extract group-specific coefficients

beta_high <- coef(robust_interaction)[
  "z_w01_p_liq_c"
]

beta_difference <- coef(robust_interaction)[
  "z_w01_p_liq_c:low_liquidity"
]

beta_low <- beta_high + beta_difference

heterogeneity_results <- data.frame(
  Group = c("High initial liquidity",
            "Low initial liquidity"),
  
  Coefficient = c(
    unname(beta_high),
    unname(beta_low)
  )
)

print(heterogeneity_results)

# Test whether the coefficients differ across groups

wald(
  robust_interaction,
  keep = "z_w01_p_liq_c:low_liquidity"
)

# Standard error of the low-liquidity coefficient

V <- vcov(robust_interaction)

term1 <- "z_w01_p_liq_c"
term2 <- "z_w01_p_liq_c:low_liquidity"

se_low <- sqrt(
  V[term1, term1] +
    V[term2, term2] +
    2 * V[term1, term2]
)

heterogeneity_results$Std_Error <- c(
  unname(se(robust_interaction)[term1]),
  se_low
)

heterogeneity_results <- heterogeneity_results %>%
  mutate(
    t_value = Coefficient / Std_Error,
    p_value = 2 * pt(
      -abs(t_value),
      df = n_distinct(analysis_data$survey_id) - 1
    )
  )

print(heterogeneity_results)

write.csv(
  heterogeneity_results,
  "output/robustness_heterogeneity.csv",
  row.names = FALSE
)

# Export extension results

etable(
  model_4,
  robust_raw,
  robust_w01,
  robust_w05,
  robust_log,
  robust_interaction,
  
  keep_raw = c("z_w01_p_liq_c", "z_liq", "log_liq"),
  
  dict = c(
    final_price_timing = "Final price",
    z_w01_p_liq_c = "Liquidity",
    z_liq_raw = "Liquidity",
    z_liq_w01 = "Liquidity",
    z_liq_w05 = "Liquidity",
    log_liq = "Liquidity",
    low_liquidity = "Low",
    survey_id = "Firm"
  ),
  
  headers = c(
    "Baseline", "0%", "1%", "5%", "Log", "Interact."
  ),
  
  extralines = list(
    "Survey controls" = rep("Yes", 6),
    "Time-varying controls" = rep("Yes", 6)
  ),
  
  title = "Extensions and Robustness Checks",
  label = "tab:extensions",
  
  signif.code = c(
    "***" = 0.001,
    "**" = 0.01,
    "*" = 0.05
  ),
  
  digits = 3,
  fitstat = ~ n,
  tex = TRUE,
  file = "output/extension_results.tex",
  replace = TRUE
)

#-------------------------------------------------------------------------------
# Check original standardization

cor(
  analysis_data$z_w01_p_liq_c,
  analysis_data$z_liq_w01
)

analysis_data %>%
  group_by(year) %>%
  summarise(
    mean_original = mean(z_w01_p_liq_c),
    sd_original = sd(z_w01_p_liq_c),
    correlation = cor(
      z_w01_p_liq_c,
      z_liq_w01
    )
  )
