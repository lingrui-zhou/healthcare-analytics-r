# Healthcare Data Manipulation
# Source extracted from the R Markdown report — see docs/03-data-manipulation.html for the full walkthrough with output and plots


library(readr)
library(dplyr)

library(ggplot2)
library(tidyr)
library(stringr)
patient_outcomes <- read_csv("../data/patient_outcomes_wide.csv")


# ==============================================================
# Part 1: Reshaping Data
# ==============================================================

wide <- read_csv("../data/patient_outcomes_wide.csv")

head(wide)

long = wide %>%
    gather(key='metric',
           value='measurment',
           -date,-unit)
head(long)

long%>%
  group_by(metric)%>%
  summarise(
    n_missing=sum(is.na(measurment)),
    pct_missing=mean(is.na(measurment))*100
  )


# ==============================================================
# Part 2: String Manipulation
# ==============================================================

dept = read_csv("../data/hospital_departments.csv")

proc = read_csv("../data/medical_procedures.csv")

dept2 <- dept %>%
  mutate(Department = str_replace(Department, "_", " "))

nrow(dept)

nrow(dept2)

nrow(long)

nrow(proc)

nrow(wide)

dept2 <- dept2 %>% 
  separate(Department, into = c("type", "specialty"), sep = " ", extra = "merge")
table(dept2$type, useNA = "ifany")

dept2 <- dept2 %>%
  unite(
    dept_code,
    type, specialty,
    sep = "_",
    remove = FALSE  # Keep original columns
  )

table(dept2$dept_code)

head(dept2)

unique(proc$Year)

length(unique(proc$Year))


# ==============================================================
# Part 3: Working with Multiple Tables
# ==============================================================

meds <- read_csv("../data/patient_medications.csv")

head(meds)

meds <- meds %>%
  filter(!is.na(medication_name) & !is.na(daily_dosage))
head(meds)

med_summary <- meds %>%
  group_by(medication_name, medication_type) %>%
  summarise(mean_dosage = mean(daily_dosage, na.rm = TRUE))

med_summary

wide_meds <- med_summary %>%
  spread(key = medication_type, value = mean_dosage)
wide_meds


# ==============================================================
# Part 4: Joining Healthcare Data
# ==============================================================

merged <- inner_join(dept, proc)

merged_by <- inner_join(dept, proc, by = "Department")

list(merged_rows = nrow(merged), merged_by_rows = nrow(merged_by))

full <- full_join(dept, proc)

nrow(full)

left <- left_join(dept, proc)

nrow(left)

right <- right_join(dept, proc)

nrow(right)


# ==============================================================
# Part 5: Advanced Data Reshaping
# ==============================================================

proc_summary <- proc %>%
  group_by(Department, Year) %>%
  summarise(
    mean_duration = mean(Avg_Duration),
    mean_complications = mean(Complication_Rate)
  ) %>%
  pivot_wider(
    names_from = Year,
    values_from = c(mean_duration, mean_complications)
  )

proc_summary

heatmap_ready <- wide %>%
  select(date, unit, starts_with("satisfaction_")) %>%
  pivot_longer(cols = starts_with("satisfaction_"), 
               names_to = "metric", 
               values_to = "score") %>%
  pivot_wider(names_from = date, values_from = score)

head(heatmap_ready)

meds_clean <- meds %>%
  filter(!is.na(route), !is.na(medication_type), !is.na(daily_dosage))

med_summary <- meds_clean %>%
  group_by(route, medication_type) %>%
  summarise(avg_dosage = mean(daily_dosage, na.rm = TRUE), .groups = "drop")

meds_wide <- med_summary %>%
  pivot_wider(
    names_from = medication_type,
    values_from = avg_dosage,
    values_fill = 0  # Fill missing combinations with 0
  )

head(meds_wide)

dept_long <- dept %>%
  pivot_longer(
    cols = c(num_beds, monthly_visits, staff_count),
    names_to = "metric",
    values_to = "value"
  )

dept_zscores <- dept_long %>%
  group_by(department_type, metric) %>%
  mutate(zscore = scale(value)) %>%
  ungroup()

head(dept_zscores %>% select(department_type, metric, value, zscore))

proc_summary <- proc %>%
  group_by(Department, Year) %>%
  summarise(total_procedures = sum(Procedure_Count, na.rm = TRUE),
            avg_complication_rate = mean(Complication_Rate, na.rm = TRUE),
            .groups = "drop")

proc_wide <- proc_summary %>%
  pivot_wider(names_from = Year,  
              values_from = c(total_procedures, avg_complication_rate))

proc_wide <- proc_wide %>%
  mutate(
    pct_change_2021 = ((total_procedures_2021 - total_procedures_2020) / total_procedures_2020) * 100,
    pct_change_2022 = ((total_procedures_2022 - total_procedures_2021) / total_procedures_2021) * 100,
    pct_change_2023 = ((total_procedures_2023 - total_procedures_2022) / total_procedures_2022) * 100)

head(proc_wide %>% select(Department, starts_with("pct_change")))


# ==============================================================
# Part 6: Applied Reshaping Problems
# ==============================================================

proc_wide <- proc %>%
  group_by(Department, Year) %>%
  summarise(across(c(Procedure_Count, Complication_Rate), 
                list(total = sum, avg = mean), na.rm = TRUE),
            .groups = "drop") %>%
  pivot_wider(names_from = Year,
              values_from = c(Procedure_Count_total, Complication_Rate_avg)) %>%
  mutate(across(starts_with("Procedure_Count_total_202"),
                ~ ((. - get(gsub("202", "202", cur_column()))) / 
                   get(gsub("202", "202", cur_column())) * 100),
                .names = "pct_change_{.col}")) %>%
  select(Department, starts_with("pct_change"))

head(proc_wide)

dept_performance <- proc %>%
  group_by(Department) %>%
  summarise(
    total_procedures = sum(Procedure_Count, na.rm = TRUE),
    avg_duration = mean(Avg_Duration, na.rm = TRUE),
    avg_complication = mean(Complication_Rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(dept, by = "Department") %>%
  mutate(
    efficiency_score = 1 / (avg_duration + 1),
    safety_score = 1 - avg_complication,
    overall_score = (efficiency_score + safety_score) / 2
  )

dept_ranking <- dept_performance %>%
  group_by(medical_specialty) %>%
  mutate(rank = dense_rank(desc(overall_score))) %>%
  ungroup()

top_departments <- dept_ranking %>%
  filter(rank == 1) %>%
  select(Department, medical_specialty, overall_score, rank)

top_departments

med_summary <- meds %>%
  group_by(medication_type, route) %>%
  summarise(
    freq_admin = n(),
    avg_dosage = mean(daily_dosage, na.rm = TRUE),
    .groups = "drop"
  )

frequency_matrix <- med_summary %>%
  pivot_wider(names_from = route, values_from = freq_admin, values_fill = 0)

dosage_matrix <- med_summary %>%
  pivot_wider(names_from = route, values_from = avg_dosage, values_fill = 0)

list("Frequency Matrix" = frequency_matrix,
     "Dosage Matrix" = dosage_matrix)
