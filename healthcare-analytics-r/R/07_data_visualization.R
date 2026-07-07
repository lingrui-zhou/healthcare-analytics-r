# Healthcare Data Visualization
# Source extracted from the R Markdown report — see docs/07-data-visualization.html for the full walkthrough with output and plots


library(readr)
library(ggplot2)
library(tidyr)
library(dplyr)
library(lubridate)
library(stringr)


# ==============================================================
# Data Description
# ==============================================================


# ==============================================================
# Read in Data
# ==============================================================

outcomes = read_csv("../data/patient_outcomes.csv")

# Convert dates and prepare data
outcomes = outcomes %>%
  mutate(date = ymd(date)) %>%
  # change column names for reshaping
  rename_with(~str_replace(., "satisfaction", ".satisfaction"), starts_with("satisfaction")) %>%
  rename_with(~str_replace(., "readmission", ".readmission"), starts_with("readmission")) %>%
  rename_with(~str_replace(., "los", ".los"), starts_with("los"))

# Make data long format
long_outcomes = gather(outcomes, "var", "value", 
                      starts_with("medical"),
                      starts_with("surgical"), 
                      starts_with("emergency"),
                      starts_with("icu"))

# Separate variable names
long_outcomes = separate(long_outcomes, var, into = c("unit", "metric"), 
                        sep = "_")

# Create dataset with just satisfaction scores
satisfaction = filter(long_outcomes, metric == "satisfaction")
satisfaction = filter(satisfaction, !is.na(value))

# Create wide format by metric type
metrics_wide = spread(long_outcomes, metric, value = value)


# ==============================================================
# Part 1: Basic Time Series Visualization
# ==============================================================

ggplot(satisfaction, aes(x = date, y = value)) + 
  geom_point() +
  theme_minimal() +
  labs(title = "Patient Satisfaction Scores", x = "Date", y = "Satisfaction Score")

ggplot(satisfaction, aes(x = date, y = value, color = unit)) +
  geom_point() +
  theme_minimal() +
  labs(title = "Satisfaction Scores by Unit", x = "Date", y = "Satisfaction Score")

ggplot(satisfaction, aes(x = date, y = value, color = unit)) +
  geom_point() +
  geom_smooth(se = FALSE) +
  theme_minimal() +
  labs(title = "Satisfaction with Trend Lines by Unit", x = "Date", y = "Satisfaction Score")

satisfaction <- satisfaction %>% mutate(weekday = wday(date, label = TRUE))
ggplot(satisfaction, aes(x = date, y = value, color = weekday)) +
  geom_point() +
  theme_minimal() +
  labs(title = "Satisfaction Scores by Day of Week", x = "Date", y = "Satisfaction Score")

unit_colors <- c(medical = "blue", surgical = "darkgreen", emergency = "red", icu = "purple")
ggplot(satisfaction, aes(x = date, y = value, color = unit)) +
  geom_point() +
  scale_color_manual(values = unit_colors) +
  theme_minimal() +
  labs(title = "Satisfaction Scores by Unit", x = "Date", y = "Satisfaction Score")


# ==============================================================
# Part 2: Faceted Visualizations
# ==============================================================

ggplot(satisfaction, aes(x = date, y = value)) +
  geom_point() +
  facet_wrap(~ unit) +
  theme_minimal() +
  labs(title = "Satisfaction Over Time by Unit", x = "Date", y = "Satisfaction Score")

ggplot(satisfaction, aes(x = date, y = value, color = unit)) +
  geom_point() +
  facet_wrap(~ weekday) +
  theme_minimal() +
  labs(title = "Satisfaction by Date and Day of Week", x = "Date", y = "Satisfaction Score")


# ==============================================================
# Part 3: Advanced Visualization Techniques
# ==============================================================

ggplot(satisfaction, aes(x = date, y = value, color = unit)) +
  geom_line(linewidth = 1) +
  labs(title = "Patient Satisfaction Trends by Unit", x = "Date", y = "Patient Satisfaction Score") +
  theme_minimal() +
  theme(text = element_text(size = 12))

icu_data <- long_outcomes %>%
  filter(unit == "icu", date >= as.Date("2023-06-01"),
         metric %in% c("satisfaction", "readmission", "los"))
ggplot(icu_data, aes(x = date, y = as.numeric(value), color = metric, linetype = metric)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c(satisfaction = "purple", readmission = "red", los = "blue")) +
  scale_linetype_manual(values = c(satisfaction = "solid", readmission = "dashed", los = "dashed")) +
  labs(title = "ICU Metrics After 2023-06-01", x = "Date", y = "Value", color = "Metric", linetype = "Metric") +
  theme_minimal() +
  theme(text = element_text(size = 12))

ggplot(metrics_wide, aes(x = los, y = readmission)) +
  geom_point(aes(color = unit, size = satisfaction), alpha = 0.7) +
  geom_smooth(aes(color = unit), method = "lm", se = FALSE, linetype = "dashed") +
  labs(title = "Length of Stay vs Readmission Rate by Unit", x = "Length of Stay (Days)", y = "Readmission Rate (%)", color = "Unit", size = "Satisfaction Score") +
  theme_minimal() +
  theme(text = element_text(size = 12))

heatmap_data <- satisfaction %>%
  mutate(day = wday(date, label = TRUE)) %>%
  group_by(unit, day) %>%
  summarise(avg_satisfaction = mean(as.numeric(value), na.rm = TRUE), .groups = "drop")
ggplot(heatmap_data, aes(x = day, y = unit, fill = avg_satisfaction)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "steelblue") +
  labs(title = "Avg Satisfaction by Day and Unit", x = "Day of Week", y = "Unit", fill = "Satisfaction") +
  theme_minimal() +
  theme(text = element_text(size = 12))

medical_data <- metrics_wide %>%
  filter(unit == "medical") %>%
  select(date, satisfaction, readmission, los) %>%
  pivot_longer(cols = c(satisfaction, readmission, los), names_to = "metric", values_to = "value") %>%
  mutate(readmission = if_else(metric == "readmission", value * 100, value))
ggplot(medical_data, aes(x = date, y = value, linetype = metric, color = metric)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(name = "Satisfaction / Readmission (%)",
                     sec.axis = sec_axis(~ ., name = "Length of Stay (days)")) +
  labs(title = "Medical Unit Metrics", x = "Date", linetype = "Metric", color = "Metric") +
  theme_minimal() +
  theme(text = element_text(size = 12))

monthly_summary <- metrics_wide %>%
  mutate(month = floor_date(date, "month")) %>%
  pivot_longer(cols = c(satisfaction, readmission, los), names_to = "metric", values_to = "value") %>%
  group_by(unit, month, metric) %>%
  summarise(mean_val = mean(as.numeric(value), na.rm = TRUE),
            sd_val = sd(as.numeric(value), na.rm = TRUE),
            .groups = "drop")
ggplot(monthly_summary, aes(x = month, y = mean_val, color = metric)) +
  geom_pointrange(aes(ymin = mean_val - sd_val, ymax = mean_val + sd_val)) +
  facet_wrap(~ unit) +
  labs(title = "Monthly Averages by Unit", x = "Month", y = "Average Value") +
  theme_minimal() +
  theme(text = element_text(size = 12), axis.text.x = element_text(angle = 45, hjust = 1))
