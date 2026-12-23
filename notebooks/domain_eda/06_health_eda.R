# Libraries
library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)

# Read file
health <- read_csv(
  "../data/processed/health_inputs_2024.csv",
  col_types = cols(
    state_fips = col_character(),
    .default = col_guess()
  )
)

# Check the dataset
dim(health)
glimpse(health)
summary(health)
head(health)

# Missing values
colSums(is.na(health))

# ============================
# Univariate Analysis
# ============================

# Select the four health indicators
health_long <- health %>%
  pivot_longer(
    cols = c(
      uninsured_rate_pct,
      uninsured_moe_pp,
      insurance_cost_single_pct,
      insurance_cost_family_pct
    ),
    names_to = "indicator",
    values_to = "value"
  )

# Descriptive statistics
descriptive_stats <- health_long %>%
  group_by(indicator) %>%
  summarise(
    mean = mean(value),
    median = median(value),
    sd = sd(value),
    min = min(value),
    max = max(value),
    iqr = IQR(value),
    .groups = "drop"
  )

print(descriptive_stats)

# Visualize distributions
ggplot(
  health_long,
  aes(x = value)
) +
  geom_histogram(
    bins = 10,
    fill = "steelblue",
    color = "white"
  ) +
  facet_wrap(
    ~ indicator,
    scales = "free_x",
    ncol = 2
  ) +
  labs(
    title = "Distribution of Health Indicators",
    subtitle = "50 US states, 2024-centered data",
    x = "Indicator value",
    y = "Number of states"
  ) +
  theme_minimal()

# Outliers
outliers <- health_long %>%
  group_by(indicator) %>%
  mutate(
    q1 = quantile(value, 0.25),
    q3 = quantile(value, 0.75),
    iqr = q3 - q1,
    lower = q1 - 1.5 * iqr,
    upper = q3 + 1.5 * iqr
  ) %>%
  filter(value < lower | value > upper) %>%
  select(
    state_name,
    indicator,
    value
  ) %>%
  arrange(indicator, desc(value))

print(outliers, n = Inf)

# ============================
# Bivariate Analysis
# ============================

# Scatterplots for Uninsured rate x Insurance cost family
ggplot(
  health,
  aes(
    x = insurance_cost_family_pct,
    y = uninsured_rate_pct
  )
) +
  geom_point(
    color = "steelblue",
    size = 2.5,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "darkred"
  ) +
  labs(
    title = "Insurance Cost Family vs Uninsured Rate",
    subtitle = "US states, 2024",
    x = "Insurance Cost per Family",
    y = "Uninsured Rate"
  ) +
  theme_minimal()

# Scatterplots for Uninsured rate x Insurance cost single
ggplot(
  health,
  aes(
    x = insurance_cost_single_pct,
    y = uninsured_rate_pct
  )
) +
  geom_point(
    color = "steelblue",
    size = 2.5,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "darkred"
  ) +
  labs(
    title = "Insurance Cost Single vs Uninsured Rate",
    subtitle = "US states, 2024",
    x = "Insurance Cost per Single Person",
    y = "Uninsured Rate"
  ) +
  theme_minimal()

# Correlations

indicators <- health %>%
  select(
    uninsured_rate_pct,
    insurance_cost_single_pct,
    insurance_cost_family_pct
  ) 

  # Person Correlations
correlations <- cor(
  indicators,
  method = "pearson"
)

round(correlations, 3)

# Sperman Correlations
spearman <- cor(indicators, method = "spearman")
round(spearman, 3)

# ============================
# Experimental Score
# ============================

health_scored <- health %>%
  mutate(
    # Lower uninsured rates receive higher scores.
    coverage_score =
      100 * percent_rank(-uninsured_rate_pct),
    
    # Lower insurance burdens receive higher scores.
    single_affordability_score =
      100 * percent_rank(-insurance_cost_single_pct),
    
    family_affordability_score =
      100 * percent_rank(-insurance_cost_family_pct),
    
    # Separate financial affordability component.
    affordability_score = (
      single_affordability_score +
        family_affordability_score
    ) / 2,
    
    # Proposed 50/50 index.
    healthcare_score = (
      0.50 * coverage_score +
        0.50 * affordability_score
    )
  )

health_scored %>%
  select(
    state_name,
    coverage_score,
    affordability_score,
    healthcare_score
  ) %>%
  arrange(desc(healthcare_score)) %>%
  head(10)

# Try different models
health_models <- health_scored %>%
  mutate(
    score_50_50 =
      0.50 * coverage_score +
      0.50 * affordability_score,
    
    score_60_40 =
      0.60 * coverage_score +
      0.40 * affordability_score,
    
    score_40_60 =
      0.40 * coverage_score +
      0.60 * affordability_score
  )

health_rankings <- health_models %>%
  mutate(
    rank_50_50 = min_rank(desc(score_50_50)),
    rank_60_40 = min_rank(desc(score_60_40)),
    rank_40_60 = min_rank(desc(score_40_60))
  )

health_rankings %>%
  select(
    state_name,
    rank_50_50,
    rank_60_40,
    rank_40_60
  ) %>%
  arrange(rank_50_50) %>%
  print(n = 50)

  # Models correlation

cor(
  health_models %>%
    select(score_50_50, score_60_40, score_40_60),
  method = "spearman"
)