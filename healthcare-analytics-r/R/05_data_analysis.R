# Healthcare Data Analysis
# Source extracted from the R Markdown report — see docs/05-data-analysis.html for the full walkthrough with output and plots



# ==============================================================
# Data Description
# ==============================================================

library(readr)
library(tidyverse)

library(dplyr)
library(lubridate)


# Read the healthcare dataset
healthcare_data = read_csv(
  "../data/synthetic_healthcare_data.csv")

print(healthcare_data)


# ==============================================================
# Part 1: Exploring Medication Classes and Factors
# ==============================================================

med_classes <- healthcare_data %>% 
  pull(medication_class) %>% 
  unique() %>% 
  sort()
med_classes

healthcare_data <- healthcare_data %>%
  mutate(medication_class = factor(medication_class, levels = c("SSRI", med_classes[med_classes != "SSRI"])))

head(healthcare_data$medication_class)

healthcare_data %>% count(medication_class)


# ==============================================================
# Part 2: Working with Numeric Data and Factors
# ==============================================================

healthcare_data <- healthcare_data %>%
  mutate(comorbidity_count = as.character(comorbidity_count))

head(healthcare_data$comorbidity_count)

healthcare_data <- healthcare_data %>%
  mutate(comorbidity_count = factor(comorbidity_count))

head(healthcare_data$comorbidity_count)

head(as.numeric(healthcare_data$comorbidity_count))

head(as.numeric(as.character(healthcare_data$comorbidity_count)))


# ==============================================================
# Part 3: Working with Dates
# ==============================================================

ymd("2023-02-14")

mdy_hm("04/22/23 03:20")

mdy_hms("04/05/2023 03:02:22")

date1 <- ymd_hms("2023-06-30 15:45:00")
date2 <- mdy("June 15, 2023")
date3 <- ymd("20230810")

month(date1); day(date1)

month(date2); day(date2)

month(date3); day(date3)

healthcare_data <- healthcare_data %>%
  mutate(next_refill = prescription_date + days(30))

healthcare_data <- healthcare_data %>%
  mutate(
    weekday = wday(prescription_date, label = TRUE),  
    month = month(prescription_date, label = TRUE),    
    quarter = quarter(prescription_date)               
  )

healthcare_data %>%
  select(prescription_date, weekday, month, quarter)

healthcare_data <- healthcare_data %>%
  mutate(
    is_weekend = wday (prescription_date) %in% c(1,7)
  )
healthcare_data %>%
  select(prescription_date, is_weekend) %>%
print()

date_diff = max(healthcare_data$prescription_date) - min(healthcare_data$prescription_date)
date_diff

healthcare_data <- healthcare_data %>%
  mutate(day_passed = Sys.Date() - prescription_date)

healthcare_data %>%
  select(prescription_date, day_passed) %>%
  head()

healthcare_data <- healthcare_data %>%
  mutate(
    treatment_end = prescription_date + days(treatment_duration_days),
    treatment_completed = treatment_end < Sys.Date()
  )


healthcare_data %>%
  select(prescription_date, treatment_duration_days, treatment_end, treatment_completed) %>%
  head()

healthcare_data <- healthcare_data %>%
  mutate(
    season = case_when(
      month(prescription_date) %in% c(12, 1, 2) ~ "Winter",
      month(prescription_date) %in% c(3, 4, 5) ~ "Spring",
      month(prescription_date) %in% c(6, 7, 8) ~ "Summer",
      month(prescription_date) %in% c(9, 10, 11) ~ "Fall"
    ),
    season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall"))
  )


healthcare_data %>%
  select(prescription_date, season) %>%
  head()
