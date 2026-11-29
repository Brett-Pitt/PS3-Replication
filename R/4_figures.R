# ==================================================
# 04 - Replication of Figure 1
# ==================================================

# 1. Figure 1A - Pooled relationship--------------------------------------------

figure_1a <- ggplot(
  analysis_data,
  aes(x = w01_p_liq_c, y = final_price_timing)
) +
  geom_smooth(
    method = "lm",
    formula = y ~ x + I(x^2),
    se = TRUE,
    level = 0.95,
    colour = "black",
    fill = "grey70"
  ) +
  labs(
    x = "Per Capita Household Liquidity (GHC)",
    y = "Final Price (GHC)"
  ) +
  scale_x_continuous(
    breaks = seq(0, 1800, 200)
  ) +
  scale_y_continuous(
    breaks = seq(12, 24, 4)
  ) +
  theme_classic()

print(figure_1a)

ggsave(
  "output/figure1a.pdf",
  plot = figure_1a,
  width = 7,
  height = 5
)



# Calculate first differences---------------------------------------------------

difference_data <- analysis_data %>%
  arrange(survey_id, year) %>%
  group_by(survey_id) %>%
  summarise(
    diff_price = last(final_price_timing) -
      first(final_price_timing),
    
    diff_liq = last(p_liq_c) -
      first(p_liq_c),
    
    .groups = "drop"
  )

# Check number of firms
dim(difference_data)

# Two-sided winsorization of liquidity differences

winsor_both <- function(x, p = 0.01) {
  
  observed <- sort(x[!is.na(x)])
  n <- length(observed)
  k <- floor(n * p)
  
  lower <- observed[k + 1]
  upper <- observed[n - k]
  
  pmax(lower, pmin(x, upper))
}

difference_data <- difference_data %>%
  mutate(
    w01_diff_liq = winsor_both(diff_liq)
  )
# 4. Figure 1B - Within-firm changes

figure_1b <- ggplot(
  difference_data,
  aes(x = w01_diff_liq, y = diff_price)
) +
  geom_smooth(
    method = "lm",
    formula = y ~ x + I(x^2),
    se = TRUE,
    level = 0.95,
    colour = "black",
    fill = "grey70"
  ) +
  labs(
    x = "Change in Per Capita Household Liquidity (GHC)",
    y = "Change in Final Price (GHC)"
  ) +
  scale_x_continuous(
    breaks = seq(-1500, 1200, 300)
  ) +
  scale_y_continuous(
    breaks = seq(-10, 10, 2)
  ) +
  theme_classic()

print(figure_1b)

ggsave(
  "output/figure1b.pdf",
  plot = figure_1b,
  width = 7,
  height = 5
)
