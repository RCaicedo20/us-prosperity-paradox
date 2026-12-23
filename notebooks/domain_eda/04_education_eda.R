# Libraries
library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)

# Read file
education <- read_csv(
  "../data/processed/education_inputs_2024.csv",
  col_types = cols(
    state_fips = col_character(),
    .default = col_guess()
  )
)

# Check the dataset
dim(education)
glimpse(education)
summary(education)
head(education)

# Explore missing values
colSums(is.na(education))

# ====================
# Univariate Analysis
# ====================

# Select the four education indicators
education_long <- education %>%
  pivot_longer(
    cols = c(
      spending_per_pupil_usd,
      pupil_teacher_ratio,
      naep_math_score,
      naep_reading_score
    ),
    names_to = "indicator",
    values_to = "value"
  )

# Descriptive statistics
descriptive_stats <- education_long %>%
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
  education_long,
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
    title = "Distribution of Education Indicators",
    subtitle = "50 US states, 2024-centered data",
    x = "Indicator value",
    y = "Number of states"
  ) +
  theme_minimal()


# Outliers
outliers <- education_long %>%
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

# ====================
# Bivariate Analysis
# ====================

# Scatterplots for Education Spending x Mathemathics Performance
ggplot(
  education,
  aes(
    x = spending_per_pupil_usd,
    y = naep_math_score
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
    title = "Education Spending vs Mathematics Performance",
    subtitle = "US states, 2024",
    x = "Spending per pupil (USD)",
    y = "NAEP Grade 8 Mathematics Score"
  ) +
  theme_minimal()

# Scatterplots for Education Spendinf x Reading Performance
ggplot(
  education,
  aes(
    x = spending_per_pupil_usd,
    y = naep_reading_score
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
    title = "Education Spending vs Reading Performance",
    subtitle = "US states, 2024",
    x = "Spending per pupil (USD)",
    y = "NAEP Grade 8 Reading Score"
  ) +
  theme_minimal()

# Pearson correlation
indicators <- education %>%
  select(
    spending_per_pupil_usd,
    pupil_teacher_ratio,
    naep_math_score,
    naep_reading_score
  )

correlations <- cor(
  indicators,
  method = "pearson"
)

round(correlations, 3)

# Spearman correlation
spearman <- cor(indicators, method = "spearman")
round(spearman, 3)

# ======================================
# Use RPP to adjust the spending value
# ======================================

affordability <- read_csv(
  "../data/processed/affordability_2024.csv",
  col_types = cols(
    state_fips = col_character(),
    .default = col_guess()
  )
)

# Keep only the regional price index.
rpp <- affordability %>%
  select(state_fips, regional_price_parity)

# Join with our education dataset.
education_adjusted <- education %>%
  left_join(
    rpp,
    by = "state_fips",
    relationship = "one-to-one"
  ) %>%
  mutate(
    spending_rpp_adjusted_usd =
      spending_per_pupil_usd /
      (regional_price_parity / 100)
  )

# Verify the transformation.
stopifnot(
  nrow(education_adjusted) == 50,
  all(education_adjusted$regional_price_parity > 0),
  !anyNA(education_adjusted$spending_rpp_adjusted_usd)
)

education_adjusted %>%
  select(
    state_name,
    spending_per_pupil_usd,
    spending_rpp_adjusted_usd
  ) %>%
  head()

# Vairiables Correlations 

education_adjusted %>%
  summarise(
    nominal_math = cor(
      spending_per_pupil_usd, naep_math_score,
      method = "spearman"
    ),
    adjusted_math = cor(
      spending_rpp_adjusted_usd, naep_math_score,
      method = "spearman"
    ),
    nominal_reading = cor(
      spending_per_pupil_usd, naep_reading_score,
      method = "spearman"
    ),
    adjusted_reading = cor(
      spending_rpp_adjusted_usd, naep_reading_score,
      method = "spearman"
    )
  )

# New correlations
adjusted_indicators <- education_adjusted %>%
  select(
    spending_rpp_adjusted_usd,
    pupil_teacher_ratio,
    naep_math_score,
    naep_reading_score
  )

cor_with_adjustment <- cor(adjusted_indicators, method = "spearman")
round(cor_with_adjustment, 3)

# ======================================
# Normalize the variables
# ======================================

education_scored <- education_adjusted %>%
  mutate(
    # Normalize outcomes
    math_score = 100 * percent_rank(naep_math_score),
    reading_score = 100 * percent_rank(naep_reading_score),
    
    # Normalize resources
    spending_score = 100 * percent_rank(spending_per_pupil_usd),
    
    # Lower pupil-teacher ratio is preferable
    staffing_score = 100 * percent_rank(-pupil_teacher_ratio),
    
    # Separate scores
    outcome_score = (math_score + reading_score) / 2,
    resource_score = (spending_score + staffing_score) / 2,
    
    # Proposed education index
    education_score = (
      0.75 * outcome_score +
        0.25 * resource_score
    )
  )

education_scored %>%
  select(
    state_name,
    outcome_score,
    resource_score,
    education_score
  ) %>%
  arrange(desc(education_score)) %>%
  head(10)

# Alternative RPP-adjusted scores
education_scored <- education_scored %>%
  mutate(
    adjusted_spending_score =
      100 * percent_rank(spending_rpp_adjusted_usd),
    
    adjusted_resource_score =
      (adjusted_spending_score + staffing_score) / 2,
    
    education_score_rpp =
      0.75 * outcome_score +
      0.25 * adjusted_resource_score
  )

education_scored %>%
  select(
    state_name,
    education_score,
    education_score_rpp
  ) %>%
  arrange(desc(education_score)) %>%
  head(10)

# Check rankings
cor(
  education_scored$education_score,
  education_scored$education_score_rpp,
  method = "spearman"
)

# ======================================
# Compare different models
# ======================================

education_models <- education_scored %>%
  mutate(
    # score 50 50
    A = 0.50 * outcome_score +
      0.50 * resource_score,
    
    # score 75 25
    B = 0.75 * outcome_score +
      0.25 * resource_score,
    
    # score 80 20
    C = 0.80 * outcome_score +
      0.20 * resource_score,
    
    # score 100 0
    D = outcome_score
  )

education_models %>%
  select(
    state_name,
    A,
    B,
    C,
    D
  ) %>%
  arrange(desc(B)) %>%
  head(10)

# Check the rankings
education_rankings <- education_models %>%
  mutate(
    rank_A = min_rank(desc(A)),
    rank_B = min_rank(desc(B)),
    rank_C = min_rank(desc(C)),
    rank_D = min_rank(desc(D))
  ) %>%
  mutate(
    change_50_50 = rank_B - rank_A,
    change_80_20 = rank_B - rank_B,
    change_100_0 = rank_B - rank_C
  )

education_rankings %>%
  select(
    state_name,
    rank_A,
    rank_B,
    rank_C,
    rank_D
  ) %>%
  arrange(rank_B) %>%
  print(n = 50)

# Top 5
top_five <- education_models %>%
  select(
    state_name,
    A,
    B,
    C,
    D
  ) %>%
  pivot_longer(
    cols = c(A, B, C, D),
    names_to = "model",
    values_to = "score"
  ) %>%
  group_by(model) %>%
  slice_max(
    order_by = score,
    n = 5,
    with_ties = FALSE
  ) %>%
  arrange(model, desc(score)) %>%
  mutate(rank = row_number()) %>%
  ungroup()

print(top_five, n = Inf)

# Scatterplot to compare model B and D
ggplot(
  education_models,
  aes(
    x = B,
    y = D
  )
) +
  geom_point(
    color = "steelblue",
    size = 2.5,
    alpha = 0.8
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "darkred"
  ) +
  coord_equal() +
  labs(
    title = "Education Score Sensitivity",
    subtitle = "75/25 model vs. academic outcomes only",
    x = "Education score: 75% outcomes",
    y = "Education score: 100% outcomes"
  ) +
  theme_minimal()

