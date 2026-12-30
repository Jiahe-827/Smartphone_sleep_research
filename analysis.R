# 7AAVDM59 Data Collection and Analysis
# Research project: Smartphone use before bedtime and sleep duration


# 1. Load packages
library(readxl)

# 2. Import data
survey <- read_excel("data/data.xlsx")
View(survey)
# 3. Data cleaning
# Create a copy of the original dataset
survey_clean <- survey
# Rename questionnaire variables
names(survey_clean)[8:44] <- c(
  "participation",
  "enrolled",
  "adult",
  "age",
  "education",
  "gender",
  "phone_nights",
  "phone_pre_min",
  "phone_after_nights",
  "phone_after_min",
  "class_nights",
  "class_bed_hour",
  "class_bed_min",
  "class_sleep_latency",
  "class_awake_min",
  "class_wake_hour",
  "class_wake_min",
  "free_nights",
  "free_bed_hour",
  "free_bed_min",
  "free_sleep_latency",
  "free_awake_min",
  "free_wake_hour",
  "free_wake_min",
  "caffeine_nights",
  "caffeine_servings",
  "nap_hour",
  "nap_min",
  "stress",
  "early_wake_days",
  "chronotype",
  "screen_hour",
  "screen_min",
  "delay_nights",
  "delay_attribution",
  "phone_purpose",
  "sleep_quality"
)
# Convert numerical variables to numeric format

numeric_vars <- c(
  "age",
  "phone_nights",
  "phone_pre_min",
  "phone_after_nights",
  "phone_after_min",
  "class_nights",
  "class_bed_hour",
  "class_bed_min",
  "class_sleep_latency",
  "class_awake_min",
  "class_wake_hour",
  "class_wake_min",
  "free_nights",
  "free_bed_hour",
  "free_bed_min",
  "free_sleep_latency",
  "free_awake_min",
  "free_wake_hour",
  "free_wake_min",
  "caffeine_nights",
  "caffeine_servings",
  "nap_hour",
  "nap_min",
  "early_wake_days",
  "screen_hour",
  "screen_min",
  "delay_nights"
)

survey_clean[numeric_vars] <- lapply(
  survey_clean[numeric_vars], as.numeric
)
# Calculate sleep duration before days with classes

survey_clean$class_sleep_min <- with(
  survey_clean,
  ((class_wake_hour * 60 + class_wake_min) -
     (class_bed_hour * 60 + class_bed_min)) %% 1440 -
    class_sleep_latency - class_awake_min
)

# Calculate sleep duration before days without classes

survey_clean$free_sleep_min <- with(
  survey_clean,
  ((free_wake_hour * 60 + free_wake_min) -
     (free_bed_hour * 60 + free_bed_min)) %% 1440 -
    free_sleep_latency - free_awake_min
)
# Calculate weighted average nightly sleep duration

survey_clean$sleep_duration_min <- with(
  survey_clean,
  ifelse(
    class_nights + free_nights == 7,
    (
      ifelse(class_nights == 0, 0, class_nights * class_sleep_min) +
        ifelse(free_nights == 0, 0, free_nights * free_sleep_min)
    ) / 7,
    NA_real_
  )
)
# Check the dependent and independent variables

summary(survey_clean$sleep_duration_min)
summary(survey_clean$phone_pre_min)

sum(is.na(survey_clean$sleep_duration_min))
sum(is.na(survey_clean$phone_pre_min))
# 4. Descriptive statistics


# 5. Correlation analysis


# 6. Regression analysis

## 6.1 Simple linear regression

## 6.2 Multiple linear regression with control variables

## 6.3 Regression diagnostics

## 6.4 Robustness checks


# 7. Data visualisation