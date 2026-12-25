# Libraries
library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)
library(psych)
library(scales)
library(cluster)
library(MASS)
library(tibble)

# Load Project's Official Palette
source("../notebooks/plot_palette.R")

# Read files

  # Economic Prosperity
economic_prosperity <- read_csv(
  "../data/processed/economic_prosperity_2024.csv"
)

  # Affordability
affordability <- read_csv(
  "../data/processed/affordability_2024.csv"
)

  # Decent Living Standards
dls <- read_csv(
  "../data/processed/dls_2024.csv"
)

# ==================================================
# Univariate Analysis
# ==================================================

  # For Economic Prosperity

# Select Indicators
economic_long <- economic_prosperity %>%
  pivot_longer(
    cols = c(
      gdp_usd,
      population,
      gdp_per_capita_usd,
      median_hourly_wage_usd,
      median_household_income_usd,
      productivity_growth_pct
    ),
    names_to = "indicator",
    values_to = "value"
  )

# Descriptive Stats
descriptive_stats_eco <- economic_long %>%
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

print(descriptive_stats_eco)

# Distribution Visualization
ggplot(
  economic_long,
  aes(x = value)
) +
  geom_histogram(
    bins = 10,
    fill = domain_colors[["economic_prosperity"]],
    color = afterglow$surface$dark$card,
    linewidth = 0.3
  ) +
  facet_wrap(
    ~ indicator,
    scales = "free_x",
    ncol = 2
  ) +
  labs(
    title = "Distribution of Economic Prosperity Indicators",
    subtitle = "50 US states · 2024",
    x = "Value (units vary by panel)",
    y = "Number of states",
    caption = "Source: processed economic prosperity dataset"
  ) +
  theme_afterglow(dark = FALSE)

  # For Affordability

# Select Indicators
affordability_long <- affordability %>%
  pivot_longer(
    cols = c(
      regional_price_parity,
      median_gross_rent_usd,
      median_renter_income_usd,
      rent_burden_pct,
      severe_rent_burden_pct
    ),
    names_to = "indicator",
    values_to = "value"
  )

# Descriptive Stats
descriptive_stats_aff <- affordability_long %>%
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

print(descriptive_stats_aff)

# Distribution Visualization
ggplot(
  affordability_long,
  aes(x = value)
) +
  geom_histogram(
    bins = 10,
    fill = domain_colors[["affordability"]],
    color = afterglow$surface$dark$card,
    linewidth = 0.3
  ) +
  facet_wrap(
    ~ indicator,
    scales = "free_x",
    ncol = 2
  ) +
  labs(
    title = "Distribution of Affordability Indicators",
    subtitle = "50 US states · 2024",
    x = "Value (units vary by panel)",
    y = "Number of states",
    caption = "Source: processed affordability dataset"
  ) +
  theme_afterglow(dark = FALSE)

  # For Decent Living Standards

# Select Indicators
dls_long <- dls %>%
  pivot_longer(
    cols = c(
      education_score,
      healthcare_score,
      food_insecurity_pct,
      very_low_food_security_pct,
      gini_coefficient
    ),
    names_to = "indicator",
    values_to = "value"
  )

# Descriptive Stats
descriptive_stats_dls <- dls_long %>%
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

print(descriptive_stats_dls)

# Distribution Visualization
ggplot(
  dls_long,
  aes(x = value)
) +
  geom_histogram(
    bins = 10,
    fill = domain_colors[["dls"]],
    color = afterglow$surface$dark$card,
    linewidth = 0.3
  ) +
  facet_wrap(
    ~ indicator,
    scales = "free_x",
    ncol = 2
  ) +
  labs(
    title = "Distribution of Decent Living Standards Indicators",
    subtitle = "50 US states · 2024",
    x = "Value (units vary by panel)",
    y = "Number of states",
    caption = "Source: processed DLS dataset"
  ) +
  theme_afterglow(dark = FALSE)

# ==================================================
# Bivariate Analysis
# ==================================================

  # For Economic Prosperity Within-domain

    # Scatterplot GDP per Capita x Median Wages
ggplot(
  economic_prosperity,
  aes(
    x = gdp_per_capita_usd,
    y = median_hourly_wage_usd
  )
) +
  geom_point(
    color = domain_colors_light[["economic_prosperity"]],
    size = 2.7,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "#0A0C09",
    fill = "#8CB31D",
    alpha = 0.16,
    linewidth = 0.9
  ) +
  scale_x_continuous(
    labels = label_dollar(
      scale = 1 / 1000,
      suffix = "k"
    )
  ) +
  scale_y_continuous(
    labels = label_dollar(accuracy = 1)
  ) +
  labs(
    title = "GDP per Capita vs. Median Hourly Wage",
    subtitle = "50 US states · 2024",
    x = "GDP per capita (USD)",
    y = "Median hourly wage (USD/hour)",
    caption = "Sources: BEA and BLS OEWS"
  ) +
  theme_afterglow(dark = FALSE)

    # Scatterplot GDP per Capita x Median Household
ggplot(
  economic_prosperity,
  aes(
    x = gdp_per_capita_usd,
    y = median_household_income_usd
  )
) +
  geom_point(
    color = domain_colors_light[["economic_prosperity"]],
    size = 2.7,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "#0A0C09",
    fill = "#8CB31D",
    alpha = 0.16,
    linewidth = 0.9
  ) +
  scale_x_continuous(
    labels = label_dollar(
      scale = 1 / 1000,
      suffix = "k"
    )
  ) +
  scale_y_continuous(
    labels = label_dollar(
      scale = 1 / 1000,
      suffix = "k"
    )
  ) +
  labs(
    title = "GDP per Capita vs. Median Household Income",
    subtitle = "50 US states · 2024",
    x = "GDP per capita (USD)",
    y = "Median household income (USD/year)",
    caption = "Sources: BEA and US Census Bureau (ACS)"
  ) +
  theme_afterglow(dark = FALSE)

  # For Affordability Within-domain

    # Scatterplot RPP x Median Rent
ggplot(
  affordability,
  aes(
    x = regional_price_parity,
    y = median_gross_rent_usd
  )
) +
  geom_point(
    color = domain_colors_light[["affordability"]],
    size = 2.7,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "#0A0C09",
    fill = "#DC7859",
    alpha = 0.16,
    linewidth = 0.9
  ) +
  scale_x_continuous(
    labels = scales::label_number(accuracy = 1)
  ) +
  scale_y_continuous(
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Regional Price Levels vs. Median Gross Rent",
    subtitle = "50 US states · 2024",
    x = "Regional Price Parity (US = 100)",
    y = "Median gross rent (USD/month)",
    caption = "Sources: BEA and US Census Bureau (ACS)"
  ) +
  theme_afterglow(dark = FALSE)

    # Scatterplot Renter Income x Rent Burden
ggplot(
  affordability,
  aes(
    x = median_renter_income_usd,
    y = rent_burden_pct
  )
) +
  geom_point(
    color = domain_colors_light[["affordability"]],
    size = 2.7,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "#0A0C09",
    fill = "#DC7859",
    alpha = 0.16,
    linewidth = 0.9
  ) +
  scale_x_continuous(
    labels = scales::label_dollar(
      scale = 1 / 1000,
      suffix = "k"
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(
      suffix = "%",
      accuracy = 1
    )
  ) +
  labs(
    title = "Renter Household Income vs. Housing Cost Burden",
    subtitle = "50 US states · 2024",
    x = "Median renter household income (USD/year)",
    y = "Rent-burdened renter households (%)",
    caption = "Source: US Census Bureau (ACS)"
  ) +
  theme_afterglow(dark = FALSE)

  # For Decent Living Standards Within-domain

    # Scatterplot Education x Healthcare
ggplot(
  dls,
  aes(
    x = education_score,
    y = healthcare_score
  )
) +
  geom_point(
    color = domain_colors_light[["dls"]],
    size = 2.7,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "#0A0C09",
    fill = "#A297CE",
    alpha = 0.16,
    linewidth = 0.9
  ) +
  scale_x_continuous(
    labels = scales::label_number(accuracy = 1)
  ) +
  scale_y_continuous(
    labels = scales::label_number(accuracy = 1)
  ) +
  labs(
    title = "Education vs. Healthcare Accessibility",
    subtitle = "50 US states · 2024-centered indicators",
    x = "Education score (0-100)",
    y = "Healthcare accessibility score (0-100)",
    caption = "Sources: NCES, Census Bureau and Commonwealth Fund"
  ) +
  theme_afterglow(dark = FALSE)

    # Scatterplot Food Insecurity x Gini
ggplot(
  dls,
  aes(
    x = gini_coefficient,
    y = food_insecurity_pct
  )
) +
  geom_point(
    color = domain_colors_light[["dls"]],
    size = 2.7,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "#0A0C09",
    fill = "#A297CE",
    alpha = 0.16,
    linewidth = 0.9
  ) +
  scale_x_continuous(
    labels = scales::label_number(
      accuracy = 0.01
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(
      suffix = "%",
      accuracy = 1
    )
  ) +
  labs(
    title = "Income Inequality vs. Food Insecurity",
    subtitle = "50 US states · 2024-centered data",
    x = "Household income inequality (Gini coefficient)",
    y = "Households experiencing food insecurity (%)",
    caption = "Sources: US Census Bureau (ACS 2024) and USDA ERS (2022–2024 pooled)"
  ) +
  theme_afterglow(dark = FALSE)

  # Within-domain relationships
    
    # Select the variables we want to investigate.
domain_variables <- list (
  "Economic Prosperity" = economic_prosperity %>%
    select(
      gdp_per_capita_usd,
      median_hourly_wage_usd,
      median_household_income_usd,
      productivity_growth_pct
    ),
  
  "Affordability" = affordability %>%
    select(
      regional_price_parity,
      median_gross_rent_usd,
      median_renter_income_usd,
      rent_burden_pct,
      severe_rent_burden_pct
    ),
  
  "Decent Living Standards" = dls %>%
    select(
      education_score,
      healthcare_score,
      food_insecurity_pct,
      very_low_food_security_pct,
      gini_coefficient
    )
)

    # Correlation matrices
for (domain in names(domain_variables)) {
  data <- domain_variables[[domain]]
  
  stopifnot(all(vapply(data, is.numeric, logical(1))))
  stopifnot(!anyNA(data))
  
  cat("\n================================\n")
  cat(domain, "\n")
  cat("================================\n")
  
  print(round(
    cor(data, method = "spearman"),
    3
  ))
}

    #  Readable labels for the report
variable_labels <- c(
  "gdp_per_capita_usd" = "GDP per capita",
  "median_hourly_wage_usd" = "Median hourly wage",
  "median_household_income_usd" = "Median household income",
  "productivity_growth_pct" = "Productivity growth",
  
  "regional_price_parity" = "Regional price parity",
  "median_gross_rent_usd" = "Median gross rent",
  "median_renter_income_usd" = "Median renter income",
  "rent_burden_pct" = "Rent burden",
  "severe_rent_burden_pct" = "Severe rent burden",
  
  "education_score" = "Education score",
  "healthcare_score" = "Healthcare score",
  "food_insecurity_pct" = "Food insecurity",
  "very_low_food_security_pct" = "Very low food security",
  "gini_coefficient" = "Gini coefficient"
)

    # Title colors identify the domain
domain_title_colors <- c(
  "Economic Prosperity" =
    domain_colors_light[["economic_prosperity"]],
  "Affordability" =
    domain_colors_light[["affordability"]],
  "Decent Living Standards" =
    domain_colors_light[["dls"]]
)

    # Visualize the result
plot_correlation <- function(data, domain) {
  
  stopifnot(
    all(vapply(data, is.numeric, logical(1))),
    !anyNA(data),
    all(names(data) %in% names(variable_labels))
  )
  
  correlation_matrix <- cor(
    data,
    method = "spearman"
  )
  
  correlation_long <- as.data.frame(
    as.table(correlation_matrix)
  )
  
  names(correlation_long) <- c(
    "variable_x", "variable_y", "rho"
  )
  
  # Preserve identical variable ordering on both axes
  correlation_long$variable_x <- factor(
    correlation_long$variable_x,
    levels = colnames(data)
  )
  
  correlation_long$variable_y <- factor(
    correlation_long$variable_y,
    levels = rev(colnames(data))
  )
  
  ggplot(
    correlation_long,
    aes(
      x = variable_x,
      y = variable_y,
      fill = rho
    )
  ) +
    geom_tile(
      color = "#F5F5EF",
      linewidth = 0.8
    ) +
    geom_text(
      aes(
        label = sprintf("%.2f", rho),
        color = abs(rho) >= 0.65
      ),
      size = 3.5,
      fontface = "bold",
      show.legend = FALSE
    ) +
    scale_color_manual(
      values = c(
        "TRUE" = "#F2F4EC",
        "FALSE" = "#0A0C09"
      )
    ) +
    scale_fill_afterglow_correlation(
      dark = FALSE,
      name = "Spearman rho",
      breaks = c(-1, -0.5, 0, 0.5, 1)
    ) +
    scale_x_discrete(
      labels = function(x) variable_labels[x]
    ) +
    scale_y_discrete(
      labels = function(x) variable_labels[x]
    ) +
    coord_fixed() +
    labs(
      title = paste("Correlations —", domain),
      subtitle = "Spearman rank correlations · 50 US states",
      x = NULL,
      y = NULL
    ) +
    theme_afterglow(dark = FALSE) +
    theme(
      panel.grid = element_blank(),
      
      plot.title = element_text(
        color = domain_title_colors[[domain]],
        face = "bold",
        size = 14
      ),
      
      axis.text.x = element_text(
        angle = 35,
        hjust = 1,
        size = 9
      ),
      
      axis.text.y = element_text(
        size = 9
      ),
      
      legend.position = "right"
    )
}


correlation_plots <- lapply(
  names(domain_variables),
  function(domain) {
    plot_correlation(
      domain_variables[[domain]],
      domain
    )
  }
)

names(correlation_plots) <- names(domain_variables)

for (plot in correlation_plots) {
  print(plot)
}

# ==================================================
# Cross-dimensioanl integration
# ==================================================

# Standardize two-digit FIPS identifiers
fix_fips <- function(df) {
  df %>%
    mutate(
      state_fips = sprintf("%02d", as.integer(state_fips))
    )
}

eco_cross <- economic_prosperity %>%
  fix_fips() %>%
  select(
    state_fips,
    state_name,
    gdp_per_capita_usd,
    median_hourly_wage_usd,
    median_household_income_usd
  )

aff_cross <- affordability %>%
  fix_fips() %>%
  select(
    state_fips,
    regional_price_parity,
    median_gross_rent_usd,
    median_renter_income_usd,
    rent_burden_pct,
    severe_rent_burden_pct
  )

dls_cross <- dls %>%
  fix_fips() %>%
  select(
    state_fips,
    education_score,
    healthcare_score,
    food_insecurity_pct,
    very_low_food_security_pct,
    gini_coefficient
  )

# Checks keys before joining
for (df in list(eco_cross, aff_cross, dls_cross)) {
  stopifnot(
    nrow(df) == 50,
    n_distinct(df$state_fips) == 50,
    !anyNA(df$state_fips)
  )
}

cross_data <- eco_cross %>%
  left_join(
    aff_cross,
    by = "state_fips",
    relationship = "one-to-one"
  ) %>%
  left_join(
    dls_cross,
    by = "state_fips",
    relationship = "one-to-one"
  )

stopifnot(
  nrow(cross_data) == 50,
  !anyNA(cross_data)
)

# GDP per capita vs living standards
target_indicators <- c(
  "regional_price_parity",
  "median_gross_rent_usd",
  "median_renter_income_usd",
  "rent_burden_pct",
  "education_score",
  "healthcare_score",
  "food_insecurity_pct",
  "gini_coefficient"
)

cross_correlations <- tibble(
  indicator = target_indicators,
  spearman_rho = sapply(
    target_indicators,
    function(indicator) {
      cor(
        cross_data$gdp_per_capita_usd,
        cross_data[[indicator]],
        method = "spearman"
      )
    }
  )
) %>%
  arrange(desc(abs(spearman_rho)))

print(cross_correlations)

# Adjustments for Affordability 
cross_data <- cross_data %>%
  mutate(
    adjusted_household_income_usd =
      median_household_income_usd /
      (regional_price_parity / 100),
    
    adjusted_renter_income_usd =
      median_renter_income_usd /
      (regional_price_parity / 100)
  )

  # Check how the relationship with prosperity changes.
purchasing_power_cor <- cross_data %>%
  select(
    gdp_per_capita_usd,
    median_household_income_usd,
    adjusted_household_income_usd,
    median_renter_income_usd,
    adjusted_renter_income_usd
  ) %>%
  cor(method = "spearman")

print(round(purchasing_power_cor, 3))

# Prosperity and non prosper states comparison
prosperity_groups <- cross_data %>%
  arrange(desc(gdp_per_capita_usd)) %>%
  mutate(
    prosperity_rank = row_number(),
    group = case_when(
      prosperity_rank <= 12 ~ "High prosperity",
      prosperity_rank > 38 ~ "Low prosperity",
      TRUE ~ "Middle states"
    )
  )

group_comparison <- prosperity_groups %>%
  filter(group != "Middle states") %>%
  group_by(group) %>%
  summarise(
    across(
      c(
        adjusted_renter_income_usd,
        rent_burden_pct,
        education_score,
        healthcare_score,
        food_insecurity_pct,
        gini_coefficient
      ),
      mean
    ),
    .groups = "drop"
  )

print(group_comparison)

# ==================================================
# Multivariate Analysis
# ==================================================

# Calculate Adjusted Hourly Wage
cross_data <- cross_data %>%
  mutate(
    adjusted_median_hourly_wage_usd = 
      median_hourly_wage_usd /
      (regional_price_parity / 100)
  )

# Clustering experiments
common_features <- c(
  "rent_burden_pct",
  "education_score",
  "healthcare_score",
  "food_insecurity_pct"
)

# Models
cluster_models <- list(
  # Model A
  A = c(
    "adjusted_household_income_usd",
    common_features
  ),
  # Model B
  B = c(
    "adjusted_household_income_usd",
    common_features,
    "gini_coefficient"
  ),
  # Model C
  C = c(
    "adjusted_household_income_usd",
    common_features,
    "gini_coefficient",
    "median_gross_rent_usd"
  ),
  # Model D
  D = c(
    "adjusted_median_hourly_wage_usd",
    common_features,
    "gini_coefficient"
  )
)

# Execution
result <- list()
assignments <- list()


library(cluster)

results <- list()
assignments <- list()

for (model_name in names(cluster_models)) {
  
  features <- cluster_models[[model_name]]
  
  X <- scale(
    cross_data[, features, drop = FALSE]
  )
  # Assert
  stopifnot(
    nrow(X) == 50,
    all(is.finite(X))
  )
  
  for (k in 2:5) {
    
    set.seed(42)
    
    fit <- kmeans(
      X,
      centers = k,
      nstart = 100
    )
    
    silhouette <- silhouette(
      fit$cluster,
      dist(X)
    )
    
    results[[paste(model_name, k, sep = "_")]] <-
      data.frame(
        model = model_name,
        k = k,
        mean_silhouette = mean(
          silhouette[, "sil_width"]
        ),
        smallest_cluster = min(
          tabulate(fit$cluster, nbins = k)
        )
      )
    
    assignments[[paste(model_name, k, sep = "_")]] <-
      data.frame(
        state_fips = cross_data$state_fips,
        state_name = cross_data$state_name,
        cluster = fit$cluster
      )
  }
}

comparison <- bind_rows(results) %>%
  arrange(model, desc(mean_silhouette))

print(comparison)

# Compare each cluster's average living-standard characteristind and median GDP per capita

candidates <- c("A_2", "B_2", "C_3", "D_2")

cluster_profiles <- list()

for (candidate in candidates) {
  
  labels <- assignments[[candidate]]
  
  clustered <- cross_data %>%
    left_join(
      labels %>% select(state_fips, cluster),
      by = "state_fips",
      relationship = "one-to-one"
    )
  
  stopifnot(
    nrow(clustered) == 50,
    !anyNA(clustered$cluster)
  )
  
  profile <- clustered %>%
    group_by(cluster) %>%
    summarise(
      n_states = n(),
      
      median_gdp_per_capita = median(
        gdp_per_capita_usd
      ),
      
      mean_adjusted_income = mean(
        adjusted_household_income_usd
      ),
      
      mean_adjusted_wage = mean(
        adjusted_median_hourly_wage_usd
      ),
      
      mean_rent_burden = mean(
        rent_burden_pct
      ),
      
      mean_education = mean(
        education_score
      ),
      
      mean_healthcare = mean(
        healthcare_score
      ),
      
      mean_food_insecurity = mean(
        food_insecurity_pct
      ),
      
      mean_gini = mean(
        gini_coefficient
      ),
      
      .groups = "drop"
    )
  
  cluster_profiles[[candidate]] <- profile
  
  cat("\nMODEL:", candidate, "\n")
  print(profile, width = Inf)
}

# States per Model
model_a_states <- cross_data %>%
  left_join(
    assignments[["A_2"]],
    by = c("state_fips", "state_name"),
    relationship = "one-to-one"
  ) %>%
  arrange(cluster, desc(gdp_per_capita_usd))

stopifnot(
  nrow(model_a_states) == 50,
  !anyNA(model_a_states$cluster)
)

print(
  model_a_states %>%
    select(
      state_name,
      cluster,
      gdp_per_capita_usd,
      adjusted_household_income_usd,
      education_score,
      healthcare_score,
      food_insecurity_pct,
      rent_burden_pct
    ),
  n = 50
)

# Original standardized features for comparison
X_original <- scale(
  cross_data[, pca_features, drop = FALSE],
  center = pca_model$center,
  scale = pca_model$scale
)

#K-means
set.seed(42)

baseline_fit <- kmeans(
  X_original,
  centers = 2,
  nstart = 100
)

baseline_silhouette <- mean(
  cluster::silhouette(
    baseline_fit$cluster,
    dist(X_original)
  )[, "sil_width"]
)

cat(
  "Baseline silhouette:",
  round(baseline_silhouette, 3),
  "\n"
)

# ==================================================
# PCA experiment
# ==================================================

# Model A
pca_features <- c(
  "median_hourly_wage_usd",
  "median_household_income_usd",
  "regional_price_parity",
  "median_gross_rent_usd",
  "median_renter_income_usd",
  "rent_burden_pct",
  "education_score",
  "healthcare_score",
  "food_insecurity_pct",
  "gini_coefficient"
)

pca_data <- cross_data %>%
  select(all_of(pca_features))

stopifnot(
  nrow(pca_data) == 50,
  ncol(pca_data) == 10,
  all(vapply(pca_data, is.numeric, logical(1))),
  !anyNA(pca_data)
)

pca_model <- prcomp(
  pca_data,
  center = TRUE,
  scale. = TRUE
)

# Explained variance
variance <- pca_model$sdev^2

pca_summary <- data.frame(
  component = paste0("PC", seq_along(variance)),
  explained_variance = variance / sum(variance),
  cumulative_variance = cumsum(variance) / sum(variance)
)

print(pca_summary)

# First four principal-component loadings
print(round(pca_model$rotation[, 1:4], 3))

# First five princial-component loadings
print(round(pca_model$rotation[, 1:5], 3))

# Scree plot

  # Prepare PCA variance data
plot_data <- pca_summary %>%
  mutate(
    pc = row_number(),
    individual_pct = explained_variance * 100,
    cumulative_pct = cumulative_variance * 100
  )

scree_plot <- ggplot(plot_data, aes(x = pc)) +
  
    # Individual explained variance
  geom_col(
    aes(y = individual_pct),
    fill = "#9FAF96",
    color = "#75856C",
    linewidth = 0.3,
    width = 0.7
  ) +
  
    # Cumulative explained variance
  geom_line(
    aes(y = cumulative_pct),
    color = "#526F12",
    linewidth = 1.15
  ) +
  
  geom_point(
    aes(y = cumulative_pct),
    color = "#526F12",
    size = 2.5
  ) +
  
    # Reference thresholds
  geom_hline(
    yintercept = c(90, 95),
    linetype = "dashed",
    color = "#919B8D",
    linewidth = 0.5
  ) +
  
    # Selected component labels
  geom_text(
    data = plot_data %>% filter(pc %in% c(4, 5)),
    aes(
      y = cumulative_pct,
      label = sprintf("%.1f%%", cumulative_pct)
    ),
    vjust = -1.2,
    color = "#0A0C09",
    size = 3.5,
    fontface = "bold"
  ) +
  
  scale_x_continuous(
    breaks = plot_data$pc
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, "%")
  ) +
  
  coord_cartesian(
    ylim = c(0, 105)
  ) +
  
  labs(
    title = "Principal Component Analysis — Scree Plot",
    subtitle = "Explained variance across 50 US states",
    x = "Principal component",
    y = "Explained variance (%)",
    caption = paste(
      "Bars: individual variance | Line: cumulative variance",
      "10 standardized indicators; GDP per capita excluded.",
      sep = "\n"
    )
  ) +
  
  theme_afterglow(dark = FALSE) +
  
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    
    plot.title = element_text(
      color = "#0A0C09",
      face = "bold",
      size = 14
    ),
    
    axis.text = element_text(
      size = 10
    )
  )

print(scree_plot)

# PCA-based K-means clustering!

original_dist <- dist(X_original)

pca_results <- list()
pca_fits <- list()
pca_assignments <- list()

for (n_pc in 2:5) {
  
  # Retain the selected principal components
  X_pca <- pca_model$x[
    , seq_len(n_pc), drop = FALSE
  ]
  
  pca_dist <- dist(X_pca)
  
  for (k in 2:5) {
    
    set.seed(42)
    
    fit <- kmeans(
      X_pca,
      centers = k,
      nstart = 100,
      iter.max = 100
    )
    
    # Separation in PCA space
    sil_pca <- silhouette(
      fit$cluster,
      pca_dist
    )
    
    # Separation in the original feature space
    sil_original <- silhouette(
      fit$cluster,
      original_dist
    )
    
    key <- paste0("PC", n_pc, "_K", k)
    
    pca_results[[key]] <- tibble(
      n_components = n_pc,
      k = k,
      explained_variance =
        pca_summary$cumulative_variance[n_pc],
      silhouette_pca =
        mean(sil_pca[, "sil_width"]),
      silhouette_original =
        mean(sil_original[, "sil_width"]),
      smallest_cluster =
        min(tabulate(fit$cluster, nbins = k))
    )
    
    pca_fits[[key]] <- fit
    
    pca_assignments[[key]] <- tibble(
      state_fips = cross_data$state_fips,
      state_name = cross_data$state_name,
      cluster = fit$cluster
    )
  }
}

pca_comparison <- bind_rows(pca_results) %>%
  arrange(desc(silhouette_original))

print(pca_comparison, n = Inf)

# Clustering performance visualization

# Prepare the data
pca_plot_data <- pca_comparison %>%
  mutate(
    clusters = factor(k)
  )

# Categorical colors for clustering configurations
cluster_palette <- categorical_colors_light[
  c(4, 5, 6, 7, 1, 2, 3)
]

cluster_levels <- levels(pca_plot_data$clusters)

stopifnot(
  length(cluster_levels) <= length(cluster_palette)
)

cluster_colors <- setNames(
  cluster_palette[seq_along(cluster_levels)],
  cluster_levels
)

pca_performance_plot <- ggplot(
  pca_plot_data,
  aes(
    x = n_components,
    y = silhouette_original,
    color = clusters,
    shape = clusters,
    group = clusters
  )
) +
  
  geom_line(
    linewidth = 1.1
  ) +
  
  geom_point(
    size = 3
  ) +
  
  scale_color_manual(
    values = cluster_colors,
    name = "Clusters (k)"
  ) +
  
  scale_shape_manual(
    values = c(16, 17, 15, 18, 8, 3, 4)[
      seq_along(cluster_levels)
    ],
    name = "Clusters (k)"
  ) +
  
  scale_x_continuous(
    breaks = sort(unique(pca_plot_data$n_components))
  ) +
  
  scale_y_continuous(
    labels = scales::label_number(accuracy = 0.01)
  ) +
  
  labs(
    title = "PCA-Based K-means Clustering Performance",
    subtitle = "50 US states · Original standardized feature space",
    x = "Number of retained principal components",
    y = "Mean silhouette score",
    caption = paste(
      "Silhouette scores evaluated in the original",
      "standardized 10-indicator feature space."
    )
  ) +
  
  theme_afterglow(dark = FALSE) +
  
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    
    plot.title = element_text(
      color = "#0A0C09",
      face = "bold",
      size = 14
    ),
    
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    
    axis.text = element_text(size = 10)
  )

print(pca_performance_plot)

# Cluster assignment across PCA dimensions
reference <- pca_assignments[["PC2_K2"]]$cluster

for (n_pc in 3:5) {
  
  key <- paste0("PC", n_pc, "_K2")
  
  other <- pca_assignments[[key]]$cluster
  
  # Account for cluster label switching (k = 2).
  agreement <- max(
    mean(reference == other),
    mean(reference != other)
  )
  
  cat(
    key,
    "- Agreement:",
    round(agreement * 100, 1),
    "%\n"
  )
}

# Original K-means compared with PCA-based
# Compare against PCA-based clusters
for (n_pc in 2:5) {
  
  key <- paste0("PC", n_pc, "_K2")
  
  other <- pca_assignments[[key]]$cluster
  
  agreement <- max(
    mean(baseline_fit$cluster == other),
    mean(baseline_fit$cluster != other)
  )
  
  cat(
    key,
    "- Agreement with baseline:",
    round(agreement * 100, 1),
    "%\n"
  )
}

# One state difference
baseline_labels <- baseline_fit$cluster
pca2_labels <- pca_assignments[["PC2_K2"]]$cluster

# Align arbitrary cluster numbers
if (mean(baseline_labels == pca2_labels) <
    mean(baseline_labels != pca2_labels)) {
  pca2_labels <- 3L - pca2_labels
}

different_states <- cross_data %>%
  mutate(
    baseline_cluster = baseline_labels,
    pca2_cluster = pca2_labels
  ) %>%
  filter(baseline_cluster != pca2_cluster)

print(different_states, width = Inf)

# Profile the PCA-baed clusters
clustered_states <- cross_data %>%
  mutate(
    cluster = pca_assignments[["PC3_K2"]]$cluster
  )

cluster_profiles <- clustered_states %>%
  group_by(cluster) %>%
  summarise(
    n_states = n(),
    
    median_gdp_per_capita =
      median(gdp_per_capita_usd),
    
    mean_hourly_wage =
      mean(median_hourly_wage_usd),
    
    mean_rpp =
      mean(regional_price_parity),
    
    mean_rent =
      mean(median_gross_rent_usd),
    
    mean_rent_burden =
      mean(rent_burden_pct),
    
    mean_education =
      mean(education_score),
    
    mean_healthcare =
      mean(healthcare_score),
    
    mean_food_insecurity =
      mean(food_insecurity_pct),
    
    mean_gini =
      mean(gini_coefficient),
    
    .groups = "drop"
  )

print(cluster_profiles, width = Inf)

# PCA scores with state identifiers
pca_states <- tibble(
  state_name = cross_data$state_name,
  PC1 = pca_model$x[, 1],
  PC2 = pca_model$x[, 2],
  PC3 = pca_model$x[, 3],
  cluster = factor(
    pca_assignments[["PC3_K2"]]$cluster
  )
)

# Cluster colors from the Afterglow categorical palette
cluster_colors <- setNames(
  c("#397969", "#9B4165"),
  levels(pca_states$cluster)
)

pca_scatter <- ggplot(
  pca_states,
  aes(
    x = PC1,
    y = PC2,
    color = cluster,
    shape = cluster
  )
) +
  
  geom_hline(
    yintercept = 0,
    color = "#CAD3C3",
    linewidth = 0.4
  ) +
  
  geom_vline(
    xintercept = 0,
    color = "#CAD3C3",
    linewidth = 0.4
  ) +
  
  geom_point(
    size = 3,
    alpha = 0.85
  ) +
  
  # Highlight Nevada
  geom_point(
    data = subset(
      pca_states,
      state_name == "Nevada"
    ),
    shape = 21,
    fill = NA,
    color = "#0A0C09",
    stroke = 1,
    size = 5,
    inherit.aes = FALSE,
    aes(x = PC1, y = PC2)
  ) +
  
  geom_text(
    data = subset(
      pca_states,
      state_name == "Nevada"
    ),
    aes(label = state_name),
    vjust = -1.3,
    color = "#0A0C09",
    fontface = "bold",
    size = 3.5,
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = cluster_colors,
    name = "Cluster"
  ) +
  
  scale_shape_manual(
    values = c(16, 17),
    name = "Cluster"
  ) +
  
  labs(
    title = "State Profiles in PCA Space",
    subtitle = paste(
      "50 US states · K-means (k = 2)",
      "using the first three principal components"
    ),
    x = "PC1 (54.9% of variance)",
    y = "PC2 (21.9% of variance)",
    caption = paste(
      "Cluster assignments use PC1–PC3;",
      "only PC1 and PC2 are displayed."
    )
  ) +
  
  coord_equal() +
  
  theme_afterglow(dark = FALSE) +
  
  theme(
    panel.grid.minor = element_blank(),
    
    plot.title = element_text(
      color = "#0A0C09",
      face = "bold",
      size = 14
    ),
    
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  )

print(pca_scatter)

# ==================================================
# Validation of the Model 3 PCs components and 2 clusters
# ==================================================

# PCA scatterplot

# Validate state alignment
assignments <- pca_assignments[["PC3_K2"]]

stopifnot(
  nrow(pca_model$x) == nrow(cross_data),
  identical(
    as.character(assignments$state_fips),
    as.character(cross_data$state_fips)
  )
)

# Create PCA visualization dataset
pca_states <- cross_data %>%
  mutate(
    PC1 = pca_model$x[, 1],
    PC2 = pca_model$x[, 2],
    PC3 = pca_model$x[, 3],
    cluster = factor(assignments$cluster)
  )

stopifnot(
  identical(levels(pca_states$cluster), c("1", "2"))
)

# Keep the cluster identities consistent
cluster_colors <- c(
  "1" = "#397969",
  "2" = "#9B4165"
)

cluster_shapes <- c(
  "1" = 16,
  "2" = 17
)

# Calculate actual explained variance
variance_pct <- 100 *
  pca_model$sdev^2 / sum(pca_model$sdev^2)

pca_scatter <- ggplot(
  pca_states,
  aes(
    x = PC1,
    y = PC2,
    color = cluster,
    shape = cluster
  )
) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#CAD3C3",
    linewidth = 0.4
  ) +
  
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "#CAD3C3",
    linewidth = 0.4
  ) +
  
  geom_point(
    size = 3,
    alpha = 0.85
  ) +
  
  # Highlight Nevada
  geom_label(
    data = filter(
      pca_states,
      state_name == "Nevada"
    ),
    aes(
      x = PC1,
      y = PC2,
      label = state_name
    ),
    inherit.aes = FALSE,
    nudge_y = 0.35,
    color = "#0A0C09",
    fill = "#FFFFFF",
    label.size = 0.25,
    size = 3.2,
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = cluster_colors,
    name = "Cluster"
  ) +
  
  scale_shape_manual(
    values = cluster_shapes,
    name = "Cluster"
  ) +
  
  scale_x_continuous(
    expand = expansion(mult = 0.08)
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = 0.10)
  ) +
  
  labs(
    title = "US State Profiles in PCA Space",
    subtitle = "K-means clusters fitted using PC1–PC3",
    x = sprintf(
      "PC1 (%.1f%% explained variance)",
      variance_pct[1]
    ),
    y = sprintf(
      "PC2 (%.1f%% explained variance)",
      variance_pct[2]
    ),
    caption = "50 US states · 2024-centered indicators"
  ) +
  
  theme_afterglow(dark = FALSE) +
  
  theme(
    plot.background = element_rect(
      fill = "#FFFFFF",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "#FFFFFF",
      color = NA
    ),
    
    panel.grid.minor = element_blank(),
    
    plot.title = element_text(
      size = 14,
      face = "bold",
      color = "#0A0C09"
    ),
    
    legend.position = "right",
    
    legend.title = element_text(
      face = "bold"
    ),
    
    plot.margin = margin(12, 12, 12, 12)
  )

print(pca_scatter)

# Cluster stability

  # Adjusted Rand Index, implemented without
  # additional package dependencies.
adjusted_rand_index <- function(a, b) {
  contingency <- table(a, b)
  
  choose2_sum <- function(x) {
    sum(x * (x - 1) / 2)
  }
  
  observed <- choose2_sum(contingency)
  rows <- choose2_sum(rowSums(contingency))
  cols <- choose2_sum(colSums(contingency))
  
  n <- sum(contingency)
  total_pairs <- n * (n - 1) / 2
  
  expected <- rows * cols / total_pairs
  denominator <- (rows + cols) / 2 - expected
  
  if (denominator == 0) return(NA_real_)
  
  (observed - expected) / denominator
}

  # Original ten PCA inputs
X_data <- cross_data %>%
  select(all_of(pca_features))

reference_labels <- pca_assignments[["PC3_K2"]]$cluster

set.seed(2026)

n_runs <- 200
sample_size <- 40

stability_runs <- vector("list", n_runs)
membership_runs <- vector("list", n_runs)

for (i in seq_len(n_runs)) {
  
  idx <- sort(sample(
    seq_len(nrow(X_data)),
    size = sample_size,
    replace = FALSE
  ))
  
    # Refit PCA using only sampled states
  pca_sub <- prcomp(
    X_data[idx, , drop = FALSE],
    center = TRUE,
    scale. = TRUE
  )
  
  X_sub <- pca_sub$x[, 1:3, drop = FALSE]
  
    # Refit K-means on sampled PCA scores
  fit_sub <- kmeans(
    X_sub,
    centers = 2,
    nstart = 100
  )
  
  reference_sub <- reference_labels[idx]
  predicted <- fit_sub$cluster
  
  ari <- adjusted_rand_index(
    reference_sub,
    predicted
  )
  
    # Align cluster labels for per-state comparison
  if (mean(predicted == reference_sub) <
      mean(predicted != reference_sub)) {
    predicted <- 3L - predicted
  }
  
  stability_runs[[i]] <- tibble(
    run = i,
    ari = ari,
    agreement = mean(predicted == reference_sub)
  )
  
  membership_runs[[i]] <- tibble(
    run = i,
    state_name = cross_data$state_name[idx],
    matches_reference = predicted == reference_sub
  )
}

stability_results <- bind_rows(stability_runs)
membership_results <- bind_rows(membership_runs)

stability_summary <- stability_results %>%
  summarise(
    mean_ari = mean(ari),
    median_ari = median(ari),
    p05_ari = quantile(ari, 0.05),
    mean_agreement = mean(agreement)
  )

print(stability_summary)

    # Visualize the stability results
      # Validate stability results
stopifnot(
  is.numeric(stability_results$ari),
  length(stability_results$ari) > 0,
  all(is.finite(stability_results$ari))
)

median_ari <- median(stability_results$ari)
n_runs <- nrow(stability_results)

stability_plot <- ggplot(
  stability_results,
  aes(x = ari)
) +
  
    # Distribution of adjusted Rand indices
  geom_histogram(
    bins = 20,
    fill = "#9FAF96",
    color = "#FFFFFF",
    linewidth = 0.4,
    alpha = 0.9
  ) +
  
    # Median stability reference
  geom_vline(
    xintercept = median_ari,
    linetype = "dashed",
    color = "#526F12",
    linewidth = 1.1
  ) +
  
  scale_x_continuous(
    labels = scales::label_number(
      accuracy = 0.1
    ),
    expand = expansion(mult = 0.04)
  ) +
  
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 5),
    expand = expansion(mult = c(0, 0.08))
  ) +
  
  labs(
    title = "Cluster Stability Across Subsamples",
    subtitle = sprintf(
      "%d subsamples · Median ARI = %.3f",
      n_runs,
      median_ari
    ),
    x = "Adjusted Rand Index (ARI)",
    y = "Number of runs",
    caption = paste(
      "Each run refits PCA and K-means on 40 states.",
      "Dashed line indicates the median ARI."
    )
  ) +
  
  theme_afterglow(dark = FALSE) +
  
  theme(
    plot.background = element_rect(
      fill = "#FFFFFF",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "#FFFFFF",
      color = NA
    ),
    
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    
    plot.title = element_text(
      color = "#0A0C09",
      face = "bold",
      size = 14
    ),
    
    axis.text = element_text(size = 10),
    
    plot.margin = margin(12, 12, 12, 12)
  )

print(stability_plot)

  # Sensitive states to subsampling
state_stability <- membership_results %>%
  group_by(state_name) %>%
  summarise(
    times_sampled = n(),
    agreement_pct = 100 * mean(matches_reference),
    .groups = "drop"
  ) %>%
  arrange(agreement_pct)

print(head(state_stability, 10))

  # GDP per cpaita comparison 
clustered_states <- cross_data %>%
  left_join(
    pca_assignments[["PC3_K2"]] %>%
      select(state_fips, cluster),
    by = "state_fips",
    relationship = "one-to-one"
  ) %>%
  mutate(
    cluster = factor(
      cluster,
      levels = c(1, 2),
      labels = c("Cluster 1", "Cluster 2")
    ),
    gdp_per_capita_thousands =
      gdp_per_capita_usd / 1000
  )

    # Check that we genuinely have 50 states in two groups.
stopifnot(
  nrow(clustered_states) == 50,
  !anyNA(clustered_states$cluster),
  nlevels(clustered_states$cluster) == 2,
  all(table(clustered_states$cluster) > 0)
)

print(table(clustered_states$cluster))

    # Numerical comparison
gdp_summary <- clustered_states %>%
  group_by(cluster) %>%
  summarise(
    n_states = n(),
    mean_gdp = mean(gdp_per_capita_usd),
    median_gdp = median(gdp_per_capita_usd),
    sd_gdp = sd(gdp_per_capita_usd),
    iqr_gdp = IQR(gdp_per_capita_usd),
    min_gdp = min(gdp_per_capita_usd),
    max_gdp = max(gdp_per_capita_usd),
    .groups = "drop"
  )

print(gdp_summary, width = Inf)

      # Visualization
cluster_colors <- c(
  "Cluster 1" = "#397969",
  "Cluster 2" = "#9B4165"
)

gdp_plot <- ggplot(
  clustered_states,
  aes(
    x = cluster,
    y = gdp_per_capita_thousands
  )
) +
  
  geom_boxplot(
    aes(fill = cluster),
    width = 0.45,
    alpha = 0.35,
    color = "#4D5848",
    linewidth = 0.65,
    outlier.shape = NA
  ) +
  
  geom_point(
    aes(color = cluster),
    position = position_jitter(
      width = 0.12,
      height = 0,
      seed = 42
    ),
    size = 2.4,
    alpha = 0.85
  ) +
  
  scale_fill_manual(
    values = cluster_colors
  ) +
  
  scale_color_manual(
    values = cluster_colors
  ) +
  
  scale_y_continuous(
    labels = scales::label_dollar(
      suffix = "k",
      accuracy = 1
    ),
    expand = expansion(mult = c(0.06, 0.08))
  ) +
  
  guides(
    fill = "none",
    color = "none"
  ) +
  
  labs(
    title = "GDP per Capita Across State Clusters",
    subtitle = "Clusters derived without GDP per capita",
    x = "PCA-based cluster",
    y = "GDP per capita (USD)",
    caption = "Each point represents one US state."
  ) +
  
  theme_afterglow(dark = FALSE) +
  
  theme(
    plot.background = element_rect(
      fill = "#FFFFFF",
      color = NA
    ),
    panel.background = element_rect(
      fill = "#FFFFFF",
      color = NA
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(
      color = "#0A0C09",
      face = "bold",
      size = 14
    ),
    plot.margin = margin(12, 12, 12, 12)
  )

print(gdp_plot)

# ==================================================
# States distance from cluster boundary
# ==================================================

fit <- pca_fits[["PC3_K2"]]

X <- pca_model$x[, 1:3, drop = FALSE]

# Calculate Euclidean distance to each centroid.
distances <- sapply(
  seq_len(nrow(fit$centers)),
  function(j) {
    sqrt(
      rowSums(
        sweep(X, 2, fit$centers[j, ], "-")^2
      )
    )
  }
)

# Verify the fitted labels correspond to
# the closest centroid.
stopifnot(
  all(max.col(-distances) == fit$cluster)
)

boundary_states <- cross_data %>%
  transmute(
    state_name,
    cluster = fit$cluster,
    nearest_distance = apply(distances, 1, min),
    second_distance = apply(distances, 1, max),
    distance_margin =
      second_distance - nearest_distance
  ) %>%
  arrange(distance_margin)

print(head(boundary_states, 10))

# Cluster profile heatmap

  # Reuse the standardization fitted during PCA
X_standardized <- scale(
  cross_data[, pca_features, drop = FALSE],
  center = pca_model$center,
  scale = pca_model$scale
)

  # Associate standardized observations with cluster assignments
profile_states <- as_tibble(X_standardized) %>%
  mutate(
    state_fips = cross_data$state_fips
  ) %>%
  left_join(
    pca_assignments[["PC3_K2"]] %>%
      select(state_fips, cluster),
    by = "state_fips",
    relationship = "one-to-one"
  ) %>%
  mutate(
    cluster = factor(
      cluster,
      levels = c(1, 2),
      labels = c("Cluster 1", "Cluster 2")
    )
  )

  # Validate before summarizing
stopifnot(
  nrow(profile_states) == 50,
  !anyNA(profile_states$cluster),
  all(table(profile_states$cluster) > 0),
  all(is.finite(as.matrix(
    profile_states[, pca_features]
  )))
)

  # Calculate mean standardized value per cluster
profile_data <- profile_states %>%
  group_by(cluster) %>%
  summarise(
    across(all_of(pca_features), mean),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = all_of(pca_features),
    names_to = "indicator",
    values_to = "mean_z"
  ) %>%
  mutate(
    indicator = factor(
      indicator,
      levels = rev(pca_features)
    )
  )

  # Readable labels
indicator_labels <- c(
  "median_hourly_wage_usd" = "Median hourly wage",
  "median_household_income_usd" = "Median household income",
  "regional_price_parity" = "Regional price parity",
  "median_gross_rent_usd" = "Median gross rent",
  "median_renter_income_usd" = "Median renter income",
  "rent_burden_pct" = "Rent burden",
  "education_score" = "Education score",
  "healthcare_score" = "Healthcare score",
  "food_insecurity_pct" = "Food insecurity",
  "gini_coefficient" = "Gini coefficient"
)

  # Symmetric color limits around zero
z_limit <- max(
  0.25,
  ceiling(max(abs(profile_data$mean_z)) * 4) / 4
)

profile_plot <- ggplot(
  profile_data,
  aes(
    x = cluster,
    y = indicator,
    fill = mean_z
  )
) +
  
  geom_tile(
    color = "#FFFFFF",
    linewidth = 1.2
  ) +
  
  geom_text(
    aes(
      label = sprintf("%+.2f", mean_z),
      color = abs(mean_z) >= 0.6 * z_limit
    ),
    size = 3.7,
    fontface = "bold",
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = c(
      "FALSE" = "#0A0C09",
      "TRUE" = "#FFFFFF"
    ),
    guide = "none"
  ) +
  
  scale_fill_gradient2(
    low = "#4C6687",
    mid = "#F5F5EF",
    high = "#B85F43",
    midpoint = 0,
    limits = c(-z_limit, z_limit),
    name = "Mean z-score"
  ) +
  
  scale_y_discrete(
    labels = function(x) indicator_labels[x]
  ) +
  
  labs(
    title = "Socioeconomic Profiles of US State Clusters",
    subtitle = "Mean standardized values across 10 PCA indicators",
    x = NULL,
    y = NULL,
    caption = paste(
      "Values are relative to the 50-state mean.",
      "Higher values do not necessarily indicate",
      "better living standards.",
      sep = "\n"
    )
  ) +
  
  theme_afterglow(dark = FALSE) +
  
  theme(
    plot.background = element_rect(
      fill = "#FFFFFF",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "#FFFFFF",
      color = NA
    ),
    
    panel.grid = element_blank(),
    
    plot.title = element_text(
      color = "#0A0C09",
      face = "bold",
      size = 14
    ),
    
    axis.text.x = element_text(
      face = "bold",
      size = 11
    ),
    
    axis.text.y = element_text(
      size = 10
    ),
    
    legend.position = "right",
    
    plot.margin = margin(12, 12, 12, 12)
  )

print(profile_plot)

# ==================================================
# Linear Discriminant Analysis!!!
# ==================================================

# PCA scores: same representation as K-means
X <- pca_model$x[, 1:3, drop = FALSE]

# Reference labels discovered by K-means
y <- factor(
  pca_assignments[["PC3_K2"]]$cluster,
  levels = c(1, 2)
)

stopifnot(
  nrow(X) == 50,
  length(y) == 50,
  all(is.finite(X))
)

# Fit LDA using the established cluster labels
lda_fit <- MASS::lda(
  x = X,
  grouping = y
)

print(lda_fit)

# Predict assignments on training data
lda_train <- predict(lda_fit, X)

# Confusion matrix
table(
  Kmeans = y,
  LDA = lda_train$class
)

# Training agreement
mean(lda_train$class == y)

# LOOCV: lda
lda_cv <- MASS::lda(
  x = X,
  grouping = y,
  CV = TRUE
)

# LOOCV: nearest centroid
nearest_centroid_cv <- function(X, y) {
  
  predictions <- character(nrow(X))
  
  for (i in seq_len(nrow(X))) {
    
    train_idx <- seq_len(nrow(X)) != i
    
    # Calculate training-set centroids by class
    centroids <- lapply(
      levels(y),
      function(group) {
        colMeans(
          X[train_idx & y == group, , drop = FALSE]
        )
      }
    )
    
    # Squared Euclidean distance
    distances <- vapply(
      centroids,
      function(center) {
        sum((X[i, ] - center)^2)
      },
      numeric(1)
    )
    
    predictions[i] <- levels(y)[
      which.min(distances)
    ]
  }
  
  predictions
}

centroid_cv <- nearest_centroid_cv(X, y)

# Predictions comparison
classification_results <- tibble(
  state_name = cross_data$state_name,
  reference_cluster = as.character(y),
  
  lda_prediction = as.character(
    lda_cv$class
  ),
  
  centroid_prediction = centroid_cv,
  
  lda_correct =
    lda_prediction == reference_cluster,
  
  centroid_correct =
    centroid_prediction == reference_cluster
)

performance <- classification_results %>%
  summarise(
    lda_agreement = mean(lda_correct),
    centroid_agreement = mean(centroid_correct),
    n_lda_disagreements = sum(!lda_correct),
    n_centroid_disagreements = sum(!centroid_correct)
  )

print(performance)

# Inspect states where either classifier disagrees
classification_results %>%
  filter(!lda_correct | !centroid_correct) %>%
  print(n = Inf)

# ==================================================
# Save the selected 2024 clustering model
# ==================================================

# Run from the notebooks/ directory
model_dir <- "../models/reference_2024"

dir.create(
  model_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

selected_fit <- pca_fits[["PC3_K2"]]
selected_assignments <- pca_assignments[["PC3_K2"]]

# Validate the selected model
stopifnot(
  length(pca_features) == 10,
  identical(
    colnames(pca_model$rotation),
    colnames(pca_model$x)
  ),
  identical(
    rownames(pca_model$rotation),
    pca_features
  ),
  nrow(selected_fit$centers) == 2,
  ncol(selected_fit$centers) == 3,
  nrow(selected_assignments) == 50,
  identical(
    as.character(selected_assignments$state_fips),
    as.character(cross_data$state_fips)
  )
)

reference_model <- list(
  version = "1.0.0",
  reference_year = 2024L,
  
  features = pca_features,
  n_components = 3L,
  
  pca = pca_model,
  centroids = selected_fit$centers,
  
  cluster_names = c(
    "1" = "Lower-income, lower-cost",
    "2" = "Higher-income, higher-cost"
  ),
  
  reference_assignments = selected_assignments
)

saveRDS(
  reference_model,
  file.path(
    model_dir,
    "state_clusters_v1.rds"
  )
)

message("2024 reference model saved.")

# ==================================================
# Validate saved reference model
# ==================================================

model <- readRDS(
  "../models/reference_2024/state_clusters_v1.rds"
)

# Apply the stored PCA transformation
new_pca_scores <- predict(
  model$pca,
  newdata = cross_data[, model$features, drop = FALSE]
)[, seq_len(model$n_components), drop = FALSE]

# Calculate squared distances to each centroid
distances <- sapply(
  seq_len(nrow(model$centroids)),
  function(j) {
    rowSums(
      sweep(
        new_pca_scores,
        2,
        model$centroids[j, ],
        "-"
      )^2
    )
  }
)

# Assign nearest cluster
predicted_clusters <- max.col(
  -distances,
  ties.method = "first"
)

# Verify all original assignments
stopifnot(
  identical(
    as.integer(predicted_clusters),
    as.integer(model$reference_assignments$cluster)
  )
)

cat("PASS: All 50 assignments reproduced.\n")
