# Healthcare Data Subsetting
# Source extracted from the R Markdown report — see docs/01-data-subsetting.html for the full walkthrough with output and plots


library(tidyverse)


# ==============================================================
# Part 1: Understanding the Data
# ==============================================================

healthcare = read_csv("../data/healthcare_costs_large.csv")

# there are 2000 rows and 15 columns
dim(healthcare)

names(healthcare)

# [1] "patient_id"         "treatment_cost"     "patient_age"        "is_emergency"       "treatment_outcome"  "is_readmitted"      "length_of_stay"     "insurance_type"  "diagnosis_code"     "complication_level" "admission_month"    "department"      "bmi"    "blood_pressure"     "heart_rate"

head(healthcare)

str(healthcare)


# ==============================================================
# Part 2: Renaming Columns
# ==============================================================

healthcare2 <- healthcare %>% 
  rename(age = patient_age, cost = treatment_cost)
names(healthcare2)

healthcare3 <- healthcare %>% 
  rename(id = patient_id, bp = blood_pressure, pulse = heart_rate)
names(healthcare3)

healthcare4 <-healthcare %>%
  rename_with(~str_remove(.,"patient_"),starts_with("patient_"))
names(healthcare4)


# ==============================================================
# Part 3: Column Selection
# ==============================================================

patient_info= select(healthcare,patient_id, patient_age, department )
names(patient_info)

vital_signs=select(healthcare,patient_id,bmi,blood_pressure,heart_rate)
names(vital_signs)

cost_data <- as.data.frame(healthcare)[, c("patient_id", "treatment_cost", "insurance_type")]
str(cost_data)


# ==============================================================
# Part 4: Row Filtering
# ==============================================================

elderly_patients = healthcare %>% 
  filter(patient_age>65) 
glimpse(elderly_patients)

nrow(elderly_patients)

emergency_cases = healthcare %>%
  filter(is_emergency == 1)
glimpse(emergency_cases)

nrow(emergency_cases)

icu_patients = healthcare %>%
  filter(department=="ICU")
glimpse(icu_patients)

nrow(icu_patients)


# ==============================================================
# Part 5: Combined Conditions
# ==============================================================

Medicare_elderly_patients = healthcare %>%
  filter(patient_age>65 & insurance_type=="Medicare") %>%
  glimpse()

Extreme_patients = healthcare %>%
  filter(department == "ICU"| department=="Emergency") %>%
  glimpse()

successful_patients = healthcare %>%
  filter(treatment_outcome == "Success" & is_readmitted =="0") %>%
  glimpse()
