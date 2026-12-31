# 7AAVDM59 Data Collection and Analysis
# Research project: Smartphone use before bedtime and sleep duration


# 1. Load packages
library(readxl)
library(flextable)
library(ggplot2)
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
# Check age

summary(survey_clean$age)
sum(is.na(survey_clean$age))
# Recode academic stress

survey_clean$stress_score <- as.numeric(
  substr(survey_clean$stress, 1, 1)
)

table(survey_clean$stress, survey_clean$stress_score,
      useNA = "ifany")
# Calculate nap duration in minutes

survey_clean$nap_duration_min <-
  survey_clean$nap_hour * 60 + survey_clean$nap_min

summary(survey_clean$nap_duration_min)
sum(is.na(survey_clean$nap_duration_min))
# Create a dataset for regression analysis

regression_data <- survey_clean[, c(
  "sleep_duration_min",
  "phone_pre_min",
  "age",
  "stress_score",
  "nap_duration_min"
)]

# Remove observations with missing regression variables

regression_data <- na.omit(regression_data)

# Check the final sample size

dim(regression_data)

# 4. Descriptive statistics
# Descriptive statistics for regression variables

descriptive_stats <- data.frame(
  N = sapply(regression_data, length),
  Mean = sapply(regression_data, mean),
  SD = sapply(regression_data, sd),
  Median = sapply(regression_data, median),
  Min = sapply(regression_data, min),
  Max = sapply(regression_data, max)
)

descriptive_stats <- round(descriptive_stats, 2)

print(descriptive_stats)
# Create a formatted descriptive statistics table

descriptive_word <- data.frame(
  Variable = c(
    "Nightly sleep duration (min)",
    "Pre-bedtime smartphone use (min)",
    "Age (years)",
    "Academic stress (1-5)",
    "Nap duration (min)"
  ),
  descriptive_stats,
  row.names = NULL
)

# Apply three-line table formatting

desc_table <- flextable(descriptive_word)

desc_table <- theme_booktabs(desc_table)
desc_table <- font(desc_table, fontname = "Times New Roman")
desc_table <- fontsize(desc_table, size = 11)
desc_table <- bold(desc_table, part = "header")
desc_table <- align(desc_table, align = "center", part = "all")
desc_table <- align(desc_table, j = "Variable", align = "left")
desc_table <- colformat_double(
  desc_table,
  j = c("Mean", "SD", "Median", "Min", "Max"),
  digits = 2
)
desc_table <- autofit(desc_table)

desc_table
# Export descriptive statistics table to Word

desc_table <- font(
  desc_table,
  fontname = "Times New Roman",
  part = "all"
)

desc_table <- fontsize(desc_table, size = 11, part = "all")

desc_table <- autofit(desc_table)

dir.create("outputs", showWarnings = FALSE)

save_as_docx(
  "Table 1. Descriptive statistics of regression variables" = desc_table,
  path = "outputs/descriptive_statistics.docx"
)
# 5. Correlation analysis
# Pearson correlation between smartphone use and sleep duration

correlation_result <- cor.test(
  regression_data$phone_pre_min,
  regression_data$sleep_duration_min,
  method = "pearson"
)

print(correlation_result)
# Calculate the correlation matrix

correlation_matrix <- cor(
  regression_data,
  method = "pearson"
)

# Display the correlation matrix
# Calculate correlation coefficients with significance stars

cor_display <- matrix(
  "",
  nrow = ncol(regression_data),
  ncol = ncol(regression_data)
)

for (i in 1:ncol(regression_data)) {
  for (j in 1:i) {
    if (i == j) {
      cor_display[i, j] <- "1.000"
    } else {
      test <- cor.test(
        regression_data[[i]],
        regression_data[[j]],
        method = "pearson"
      )
      
      p <- test$p.value
      
      stars <- ifelse(
        p < 0.001, "***",
        ifelse(p < 0.01, "**",
               ifelse(p < 0.05, "*", ""))
      )
      
      cor_display[i, j] <- paste0(
        sprintf("%.3f", test$estimate),
        stars
      )
    }
  }
}

# Prepare the correlation table

cor_word <- data.frame(
  Variable = c(
    "1. Nightly sleep duration",
    "2. Pre-bedtime smartphone use",
    "3. Age",
    "4. Academic stress",
    "5. Nap duration"
  ),
  cor_display,
  row.names = NULL
)

names(cor_word) <- c("Variable", "1", "2", "3", "4", "5")

# Create a three-line correlation table

cor_table <- flextable(cor_word)
cor_table <- theme_booktabs(cor_table)

cor_table <- add_footer_lines(
  cor_table,
  values = "Note. * p < .05; ** p < .01; *** p < .001."
)

cor_table <- font(
  cor_table,
  fontname = "Times New Roman",
  part = "all"
)

cor_table <- fontsize(cor_table, size = 11, part = "all")
cor_table <- bold(cor_table, part = "header")
cor_table <- align(cor_table, align = "center", part = "all")
cor_table <- align(cor_table, j = "Variable", align = "left")
cor_table <- align(cor_table, align = "left", part = "footer")
cor_table <- autofit(cor_table)

cor_table

# Export the correlation table to Word

save_as_docx(
  "Table 2. Pearson correlation matrix (N = 199)" = cor_table,
  path = "outputs/correlation_matrix.docx"
)
print(round(correlation_matrix, 3))

# 6. Regression analysis
## 6.1 Simple linear regression
# Estimate the simple linear regression model

model1 <- lm(
  sleep_duration_min ~ phone_pre_min,
  data = regression_data
)

# Display the regression results
summary(model1)
# Prepare simple linear regression results

model1_summary <- summary(model1)
coef1 <- model1_summary$coefficients
p1 <- coef1[, 4]

# Add significance stars

stars1 <- ifelse(
  p1 < 0.001, "***",
  ifelse(p1 < 0.01, "**",
         ifelse(p1 < 0.05, "*", ""))
)

# Create the regression results table

model1_word <- data.frame(
  Variable = c(
    "Constant",
    "Pre-bedtime smartphone use",
    "Observations",
    "R-squared",
    "Adjusted R-squared",
    "F-statistic"
  ),
  Coefficient = c(
    paste0(sprintf("%.3f", coef1[, 1]), stars1),
    nobs(model1),
    sprintf("%.3f", model1_summary$r.squared),
    sprintf("%.3f", model1_summary$adj.r.squared),
    sprintf("%.3f", model1_summary$fstatistic[1])
  ),
  SE = c(sprintf("%.3f", coef1[, 2]), rep("", 4)),
  t = c(sprintf("%.3f", coef1[, 3]), rep("", 4)),
  p = c(
    ifelse(p1 < 0.001, "< .001", sprintf("%.4f", p1)),
    rep("", 4)
  ),
  row.names = NULL
)

# Apply three-line table formatting

model1_table <- flextable(model1_word)
model1_table <- theme_booktabs(model1_table)

model1_table <- add_footer_lines(
  model1_table,
  values = c(
    "Note. Dependent variable: nightly sleep duration (minutes).",
    "SE = standard error.",
    "* p < .05; ** p < .01; *** p < .001."
  )
)

model1_table <- font(
  model1_table,
  fontname = "Times New Roman",
  part = "all"
)

model1_table <- fontsize(model1_table, size = 11, part = "all")
model1_table <- bold(model1_table, part = "header")
model1_table <- align(model1_table, align = "center", part = "all")
model1_table <- align(model1_table, j = "Variable", align = "left")
model1_table <- align(model1_table, align = "left", part = "footer")
model1_table <- autofit(model1_table)

model1_table

# Export simple linear regression results to Word

save_as_docx(
  "Table 3. Simple linear regression results" = model1_table,
  path = "outputs/simple_linear_regression.docx"
)
## 6.2 Multiple linear regression with control variables
# Estimate multiple linear regression with control variables

model2 <- lm(
  sleep_duration_min ~ phone_pre_min +
    age +
    stress_score +
    nap_duration_min,
  data = regression_data
)

# Display the regression results

summary(model2)
# Prepare multiple linear regression results

model2_summary <- summary(model2)
coef2 <- model2_summary$coefficients
p2 <- coef2[, 4]

# Add significance stars

stars2 <- ifelse(
  p2 < 0.001, "***",
  ifelse(p2 < 0.01, "**",
         ifelse(p2 < 0.05, "*", ""))
)

# Create the regression results table

model2_word <- data.frame(
  Variable = c(
    "Constant",
    "Pre-bedtime smartphone use",
    "Age",
    "Academic stress",
    "Nap duration",
    "Observations",
    "R-squared",
    "Adjusted R-squared",
    "F-statistic"
  ),
  Coefficient = c(
    paste0(sprintf("%.3f", coef2[, 1]), stars2),
    nobs(model2),
    sprintf("%.3f", model2_summary$r.squared),
    sprintf("%.3f", model2_summary$adj.r.squared),
    sprintf("%.3f", model2_summary$fstatistic[1])
  ),
  SE = c(sprintf("%.3f", coef2[, 2]), rep("", 4)),
  t = c(sprintf("%.3f", coef2[, 3]), rep("", 4)),
  p = c(
    ifelse(p2 < 0.001, "< .001", sprintf("%.4f", p2)),
    rep("", 4)
  ),
  row.names = NULL
)

# Apply three-line table formatting

model2_table <- flextable(model2_word)
model2_table <- theme_booktabs(model2_table)

model2_table <- add_footer_lines(
  model2_table,
  values = c(
    "Note. Dependent variable: nightly sleep duration (minutes).",
    "SE = standard error.",
    "* p < .05; ** p < .01; *** p < .001."
  )
)

model2_table <- font(
  model2_table,
  fontname = "Times New Roman",
  part = "all"
)

model2_table <- fontsize(model2_table, size = 11, part = "all")
model2_table <- bold(model2_table, part = "header")
model2_table <- align(model2_table, align = "center", part = "all")
model2_table <- align(model2_table, j = "Variable", align = "left")
model2_table <- align(model2_table, align = "left", part = "footer")
model2_table <- autofit(model2_table)

model2_table

# Export multiple linear regression results to Word

save_as_docx(
  "Table 4. Multiple linear regression results" = model2_table,
  path = "outputs/multiple_linear_regression.docx"
)
## 6.3 Regression diagnostics
# Multicollinearity test (VIF)

predictor_names <- c(
  "phone_pre_min",
  "age",
  "stress_score",
  "nap_duration_min"
)

vif_values <- sapply(predictor_names, function(var) {
  
  auxiliary_model <- lm(
    reformulate(
      setdiff(predictor_names, var),
      response = var
    ),
    data = regression_data
  )
  
  1 / (1 - summary(auxiliary_model)$r.squared)
})

# Display VIF results

print(round(vif_values, 3))
# Prepare VIF results table

vif_word <- data.frame(
  Variable = c(
    "Pre-bedtime smartphone use",
    "Age",
    "Academic stress",
    "Nap duration"
  ),
  VIF = as.numeric(vif_values[predictor_names])
)

# Apply three-line table formatting

vif_table <- flextable(vif_word)
vif_table <- theme_booktabs(vif_table)

vif_table <- font(
  vif_table,
  fontname = "Times New Roman",
  part = "all"
)

vif_table <- fontsize(vif_table, size = 11, part = "all")
vif_table <- bold(vif_table, part = "header")
vif_table <- align(vif_table, align = "center", part = "all")
vif_table <- align(vif_table, j = "Variable", align = "left")
vif_table <- colformat_double(vif_table, j = "VIF", digits = 3)
vif_table <- autofit(vif_table)

vif_table

# Export VIF results to Word

save_as_docx(
  "Table 5. Variance inflation factor (VIF) results" = vif_table,
  path = "outputs/vif_results.docx"
)
# 7. Data visualisation
# Scatter plot with linear regression line

scatter_plot <- ggplot(
  regression_data,
  aes(
    x = phone_pre_min,
    y = sleep_duration_min
  )
) +
  geom_point(
    colour = "grey40",
    alpha = 0.6,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    level = 0.95,
    colour = "#245784",
    fill = "#B8D0E5"
  ) +
  labs(
    x = "Pre-bedtime smartphone use (minutes)",
    y = "Nightly sleep duration (minutes)"
  ) +
  theme_classic(
    base_size = 12,
    base_family = "Times New Roman"
  )

print(scatter_plot)

# Export the scatter plot

ggsave(
  filename = "outputs/scatter_plot.png",
  plot = scatter_plot,
  width = 6.5,
  height = 4.5,
  units = "in",
  dpi = 300,
  bg = "white"
)