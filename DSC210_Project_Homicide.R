# dsc 210 project: predicting and classifying national homicide rates

library(tidyverse)
library(e1071)


# import

raw <- read_csv(
  "data/firearm_homicides_country_year.csv",
  na = c("", "NA", "?", "Missing")
)

glimpse(raw)

dim(raw)

raw %>%
  summarise(
    n_rows = n(),
    n_countries = n_distinct(iso3),
    first_year = min(year),
    last_year = max(year)
  ) %>%
  print(width = Inf)


# missing values

missing_raw <- raw %>%
  summarise(
    across(
      everything(),
      ~sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  mutate(
    pct_missing = 100 * n_missing / nrow(raw)
  ) %>%
  filter(n_missing > 0) %>%
  arrange(desc(n_missing))

print(missing_raw, n = Inf, width = Inf)


# plot for missing values

missing_raw %>%
  filter(
    variable %in% c(
      "homicide_rate",
      "firearm_homicide_rate",
      "gdp_per_capita_usd",
      "unemployment_pct",
      "gini_index",
      "secondary_school_enrollment_pct",
      "military_spending_pct_gdp"
    )
  ) %>%
  ggplot(
    aes(
      x = reorder(variable, pct_missing),
      y = pct_missing
    )
  ) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Missing Values in Candidate Variables",
    x = "Variable",
    y = "Missing (%)"
  )


# duplicates

nrow(raw) - nrow(distinct(raw))

raw %>%
  count(iso3, year) %>%
  filter(n > 1)

raw %>%
  count(iso3) %>%
  summarise(
    min_years = min(n),
    mean_years = mean(n),
    max_years = max(n)
  )


# category labels

raw %>%
  count(region, sort = TRUE)

raw %>%
  count(income_group, sort = TRUE)


# impossible and unusual values

raw %>%
  summarise(
    across(
      where(is.numeric),
      list(
        min = ~min(., na.rm = TRUE),
        max = ~max(., na.rm = TRUE)
      )
    )
  ) %>%
  print(width = Inf)


# cleaning/wrangling

clean <- raw %>%
  mutate(
    log2_gdp = log(
      gdp_per_capita_usd,
      base = 2
    ),
    high_violence = case_when(
      homicide_rate >= 10 ~ "High",
      homicide_rate < 10 ~ "Not High",
      TRUE ~ NA_character_
    ),
    region_group = case_when(
      region %in% c("Europe & Central Asia", "North America") ~
        "Europe, C. Asia & N. America",
      region == "Middle East, North Africa, Afghanistan & Pakistan" ~
        "Middle East, N. Africa, Afg. & Pak.",
      TRUE ~ region
    ),
    zero_homicide = case_when(
      homicide_rate == 0 ~ TRUE,
      homicide_rate > 0 ~ FALSE,
      TRUE ~ NA
    ),
    extreme_homicide = case_when(
      homicide_rate > 50 ~ TRUE,
      homicide_rate <= 50 ~ FALSE,
      TRUE ~ NA
    )
  )

clean %>%
  count(region, region_group)

clean %>%
  count(high_violence)


# flagged values

clean %>%
  filter(
    zero_homicide == TRUE |
      extreme_homicide == TRUE
  ) %>%
  count(zero_homicide, extreme_homicide)

clean %>%
  filter(
    zero_homicide == TRUE |
      extreme_homicide == TRUE
  ) %>%
  select(
    country,
    year,
    population,
    homicide_rate
  ) %>%
  arrange(desc(homicide_rate)) %>%
  print(n = Inf)

clean %>%
  filter(male_15_64_share_pct > 60) %>%
  select(
    country,
    year,
    male_15_64_share_pct
  )

clean %>%
  summarise(
    enrolment_over_100 = sum(secondary_school_enrollment_pct > 100, na.rm = TRUE)
  )


# final modelling sample

model_data <- clean %>%
  filter(
    !is.na(homicide_rate),
    !is.na(log2_gdp),
    !is.na(unemployment_pct),
    !is.na(urban_population_pct),
    !is.na(male_15_64_share_pct)
  ) %>%
  mutate(
    high_violence = factor(
      high_violence,
      levels = c("Not High", "High")
    ),
    region_group = factor(region_group)
  )

model_data %>%
  summarise(
    n_rows = n(),
    n_countries = n_distinct(iso3)
  )

model_data %>%
  group_by(region) %>%
  summarise(
    n_countries = n_distinct(iso3),
    median_rate = median(homicide_rate),
    .groups = "drop"
  )


# countries dropped from the modelling sample

clean %>%
  filter(!(iso3 %in% model_data$iso3)) %>%
  group_by(country, income_group) %>%
  summarise(
    median_population = median(population),
    .groups = "drop"
  ) %>%
  arrange(median_population) %>%
  print(n = Inf)


# gini index (not used for model)

model_data %>%
  filter(!is.na(gini_index)) %>%
  summarise(
    n_rows = n(),
    r_gini = cor(gini_index, homicide_rate)
  )


# distribution of the target

model_data %>%
  summarise(
    mean_rate = mean(homicide_rate),
    median_rate = median(homicide_rate),
    sd_rate = sd(homicide_rate),
    min_rate = min(homicide_rate),
    max_rate = max(homicide_rate)
  ) %>%
  print(width = Inf)


# plot for homicide rate distribution

model_data %>%
  ggplot(
    aes(x = homicide_rate)
  ) +
  geom_histogram(
    binwidth = 2
  ) +
  labs(
    title = "Distribution of Homicide Rates",
    subtitle = "One observation = one country-year",
    x = "Homicides per 100,000 people",
    y = "Number of country-years"
  )


# class balance

model_data %>%
  count(high_violence) %>%
  mutate(
    proportion = n / sum(n)
  )


# plot for class balance

model_data %>%
  ggplot(
    aes(x = high_violence)
  ) +
  geom_bar() +
  labs(
    title = "Class Balance of the Classification Target",
    x = "Homicide rate group (High = 10+ per 100,000)",
    y = "Number of country-years"
  )


# region summary

model_data %>%
  group_by(region_group) %>%
  summarise(
    n_rows = n(),
    n_countries = n_distinct(iso3),
    mean_rate = mean(homicide_rate),
    median_rate = median(homicide_rate),
    pct_high = 100 * mean(high_violence == "High"),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_rate)) %>%
  print(width = Inf)


# plot for homicide rate by region

model_data %>%
  ggplot(
    aes(
      x = reorder(region_group, homicide_rate),
      y = homicide_rate
    )
  ) +
  geom_boxplot() +
  coord_flip() +
  labs(
    title = "Homicide Rates by Region",
    x = "Region",
    y = "Homicides per 100,000 people"
  )


# plot for gdp vs homicide rate

model_data %>%
  ggplot(
    aes(
      x = log2_gdp,
      y = homicide_rate
    )
  ) +
  geom_point(alpha = 0.3) +
  geom_smooth(
    method = "lm",
    se = FALSE
  ) +
  labs(
    title = "GDP per Capita and Homicide Rate",
    x = "log2(GDP per capita, US$)",
    y = "Homicides per 100,000 people"
  )


# correlations with target var

model_data %>%
  summarise(
    r_log2_gdp = cor(log2_gdp, homicide_rate),
    r_unemployment = cor(unemployment_pct, homicide_rate),
    r_urban = cor(urban_population_pct, homicide_rate),
    r_male_share = cor(male_15_64_share_pct, homicide_rate)
  ) %>%
  print(width = Inf)


# train/test split by country (75/25)

set.seed(210)

country_ids <- model_data %>%
  distinct(iso3)

n_train_countries <- round(0.75 * nrow(country_ids))

train_countries <- country_ids %>%
  sample_n(n_train_countries)

train <- model_data %>%
  filter(iso3 %in% train_countries$iso3)

test <- model_data %>%
  filter(!(iso3 %in% train_countries$iso3))

nrow(train)
nrow(test)
n_distinct(train$iso3)
n_distinct(test$iso3)

stopifnot(
  nrow(train) + nrow(test) == nrow(model_data),
  sum(unique(test$iso3) %in% unique(train$iso3)) == 0,
  all(unique(test$region_group) %in% unique(train$region_group))
)

train %>%
  count(high_violence) %>%
  mutate(proportion = n / sum(n))

test %>%
  count(high_violence) %>%
  mutate(proportion = n / sum(n))

sort(unique(test$country))


# regression: baseline

baseline_value <- mean(
  train$homicide_rate
)

baseline_value

baseline_results <- test %>%
  mutate(
    predicted = baseline_value,
    residual = homicide_rate - predicted,
    abs_error = abs(residual),
    sq_error = residual^2
  ) %>%
  summarise(
    mae = mean(abs_error),
    rmse = sqrt(mean(sq_error))
  )

baseline_results


# regression: simple linear model

model1 <- lm(
  homicide_rate ~ log2_gdp,
  data = train
)

coef(model1)
summary(model1)

predictions1 <- test %>%
  mutate(
    predicted = predict(
      model1,
      newdata = test
    ),
    residual = homicide_rate - predicted,
    abs_error = abs(residual),
    sq_error = residual^2
  )

model1_results <- predictions1 %>%
  summarise(
    mae = mean(abs_error),
    rmse = sqrt(mean(sq_error))
  )

model1_results


# regression: multiple linear model

model2 <- lm(
  homicide_rate ~ log2_gdp +
    unemployment_pct +
    urban_population_pct +
    male_15_64_share_pct +
    region_group,
  data = train
)

coef(model2)
summary(model2)

predictions2 <- test %>%
  mutate(
    predicted = predict(
      model2,
      newdata = test
    ),
    residual = homicide_rate - predicted,
    abs_error = abs(residual),
    sq_error = residual^2
  )

model2_results <- predictions2 %>%
  summarise(
    mae = mean(abs_error),
    rmse = sqrt(mean(sq_error))
  )

model2_results


# regression: model comparison

model_compare <- tibble(
  model = c(
    "Baseline: training mean",
    "Simple: log2 GDP",
    "Multiple: GDP + unemployment + urban + male share + region"
  ),
  mae = c(
    baseline_results$mae,
    model1_results$mae,
    model2_results$mae
  ),
  rmse = c(
    baseline_results$rmse,
    model1_results$rmse,
    model2_results$rmse
  )
)

print(model_compare, width = Inf)


# plot for regression rmse

model_compare %>%
  ggplot(
    aes(
      x = reorder(model, rmse),
      y = rmse
    )
  ) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Test-Set RMSE by Regression Model",
    x = "Model",
    y = "RMSE (homicides per 100,000)"
  )


# plot for actual vs predicted

predictions2 %>%
  ggplot(
    aes(
      x = homicide_rate,
      y = predicted
    )
  ) +
  geom_point(alpha = 0.4) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  labs(
    title = "Actual vs Predicted Homicide Rates (Test Set)",
    subtitle = "Multiple linear regression; dashed line = perfect prediction",
    x = "Actual homicides per 100,000",
    y = "Predicted homicides per 100,000"
  )


# regression: error diagnosis

predictions2 %>%
  arrange(desc(abs_error)) %>%
  select(
    country,
    year,
    homicide_rate,
    predicted,
    residual
  ) %>%
  head(10)

predictions2 <- predictions2 %>%
  mutate(
    base_abs_error = abs(homicide_rate - baseline_value)
  )

predictions2 %>%
  summarise(
    pct_rows_model_closer = 100 * mean(abs_error < base_abs_error),
    median_abs_error_model2 = median(abs_error),
    median_abs_error_baseline = median(base_abs_error)
  ) %>%
  print(width = Inf)

predictions2 %>%
  group_by(region_group) %>%
  summarise(
    n_rows = n(),
    n_countries = n_distinct(iso3),
    mean_actual = mean(homicide_rate),
    mean_predicted = mean(predicted),
    mae_model2 = mean(abs_error),
    mae_baseline = mean(base_abs_error),
    .groups = "drop"
  ) %>%
  print(width = Inf)

predictions2 %>%
  group_by(country, region_group) %>%
  summarise(
    mean_actual = mean(homicide_rate),
    mean_predicted = mean(predicted),
    mean_residual = mean(residual),
    .groups = "drop"
  ) %>%
  arrange(desc(abs(mean_residual))) %>%
  head(8) %>%
  print(width = Inf)

predictions2 %>%
  summarise(
    share_sq_error_south_africa =
      sum(sq_error[country == "South Africa"]) / sum(sq_error)
  )

predictions2 %>%
  filter(country != "South Africa") %>%
  summarise(
    mae_model2 = mean(abs_error),
    rmse_model2 = sqrt(mean(sq_error)),
    mae_baseline = mean(base_abs_error),
    rmse_baseline = sqrt(mean(base_abs_error^2))
  ) %>%
  print(width = Inf)


# classification: majority-class baseline

train %>%
  count(high_violence) %>%
  mutate(
    proportion = n / sum(n)
  )

majority_results <- test %>%
  mutate(
    predicted = "Not High"
  ) %>%
  summarise(
    accuracy = mean(predicted == high_violence),
    sensitivity = sum(predicted == "High" & high_violence == "High") /
      sum(high_violence == "High"),
    specificity = sum(predicted == "Not High" & high_violence == "Not High") /
      sum(high_violence == "Not High")
  )

majority_results


# classification: naive bayes a (economic predictors)

nb_model_a <- naiveBayes(
  high_violence ~ log2_gdp +
    unemployment_pct +
    urban_population_pct +
    male_15_64_share_pct,
  data = train
)

nb_model_a

nb_predictions_a <- test %>%
  mutate(
    predicted = predict(
      nb_model_a,
      newdata = test
    )
  )

nb_predictions_a %>%
  count(high_violence, predicted)

nb_results_a <- nb_predictions_a %>%
  summarise(
    accuracy = mean(predicted == high_violence),
    sensitivity = sum(predicted == "High" & high_violence == "High") /
      sum(high_violence == "High"),
    specificity = sum(predicted == "Not High" & high_violence == "Not High") /
      sum(high_violence == "Not High"),
    false_positives = sum(predicted == "High" & high_violence == "Not High"),
    false_negatives = sum(predicted == "Not High" & high_violence == "High")
  )

print(nb_results_a, width = Inf)


# classification: naive bayes b (economic predictors + region)

nb_model_b <- naiveBayes(
  high_violence ~ log2_gdp +
    unemployment_pct +
    urban_population_pct +
    male_15_64_share_pct +
    region_group,
  data = train
)

nb_model_b

nb_predictions_b <- test %>%
  mutate(
    predicted = predict(
      nb_model_b,
      newdata = test
    )
  )

nb_predictions_b %>%
  count(high_violence, predicted)

nb_results_b <- nb_predictions_b %>%
  summarise(
    accuracy = mean(predicted == high_violence),
    sensitivity = sum(predicted == "High" & high_violence == "High") /
      sum(high_violence == "High"),
    specificity = sum(predicted == "Not High" & high_violence == "Not High") /
      sum(high_violence == "Not High"),
    false_positives = sum(predicted == "High" & high_violence == "Not High"),
    false_negatives = sum(predicted == "Not High" & high_violence == "High")
  )

print(nb_results_b, width = Inf)

nb_predictions_b %>%
  filter(
    high_violence == "High",
    predicted == "Not High"
  ) %>%
  count(country, sort = TRUE)

nb_predictions_b %>%
  filter(
    high_violence == "Not High",
    predicted == "High"
  ) %>%
  count(country, sort = TRUE)


# classification: model comparison

class_compare <- tibble(
  model = c(
    "Majority class: always Not High",
    "Naive Bayes A: economic predictors",
    "Naive Bayes B: economic predictors + region"
  ),
  accuracy = c(
    majority_results$accuracy,
    nb_results_a$accuracy,
    nb_results_b$accuracy
  ),
  sensitivity = c(
    majority_results$sensitivity,
    nb_results_a$sensitivity,
    nb_results_b$sensitivity
  ),
  specificity = c(
    majority_results$specificity,
    nb_results_a$specificity,
    nb_results_b$specificity
  )
)

print(class_compare, width = Inf)


# plot for classification accuracy

class_compare %>%
  ggplot(
    aes(
      x = reorder(model, accuracy),
      y = accuracy
    )
  ) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Test-Set Accuracy by Classification Model",
    x = "Model",
    y = "Accuracy"
  )


# naive bayes independence check

train %>%
  summarise(
    gdp_urban = cor(log2_gdp, urban_population_pct),
    gdp_male_share = cor(log2_gdp, male_15_64_share_pct),
    gdp_unemployment = cor(log2_gdp, unemployment_pct),
    urban_male_share = cor(urban_population_pct, male_15_64_share_pct),
    urban_unemployment = cor(urban_population_pct, unemployment_pct),
    male_share_unemployment = cor(male_15_64_share_pct, unemployment_pct)
  ) %>%
  print(width = Inf)

train %>%
  group_by(high_violence) %>%
  summarise(
    gdp_urban = cor(log2_gdp, urban_population_pct),
    gdp_male_share = cor(log2_gdp, male_15_64_share_pct),
    .groups = "drop"
  )
