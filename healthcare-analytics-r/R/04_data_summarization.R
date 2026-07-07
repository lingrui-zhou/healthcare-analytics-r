# Healthcare Data Summarization
# Source extracted from the R Markdown report — see docs/04-data-summarization.html for the full walkthrough with output and plots



# ==============================================================
# Data Description
# ==============================================================

library(readr)
library(dplyr)

library(tidyverse)

library(ggplot2)
library(corrplot)

# Read the hospital departments dataset
hospital_dept = read_csv("../data/hospital_departments.csv")

problems(hospital_dept)


# ==============================================================
# Part 1: Basic Counts and Sums
# ==============================================================

nrow(hospital_dept)

hospital_dept %>%
  summarise(total_beds = sum(num_beds,na.rm = TRUE),
            total_patient_visits = sum(monthly_visits,na.rm = TRUE))


# ==============================================================
# Part 2: Department Analysis
# ==============================================================

num_department_types <- hospital_dept %>% 
  summarize(n_types = n_distinct(department_type)) %>%
  pull(n_types)

departments_summary <- hospital_dept %>%
  group_by(department_type) %>%
  summarise(
    total_beds = sum(num_beds, na.rm = TRUE),
    avg_length = round(mean(length_of_stay, na.rm = TRUE), 1),
    .groups = "drop"
  )

dept_most_beds <- departments_summary %>%
  arrange(desc(total_beds)) %>%
  slice(1)  # Gets the top row

dept_longest_stay <- departments_summary %>%
  arrange(desc(avg_length)) %>%
  slice(1)

cat("Number of department types:", num_department_types, "\n\n")

cat("Department with most beds:\n")

print(dept_most_beds)

cat("\nDepartment with longest average stay:\n")

print(dept_longest_stay)

hospital_dept %>% 
  summarise(n_specialties = n_distinct(medical_specialty)) %>% 
  print()

hospital_dept %>% 
  group_by(medical_specialty) %>% 
  summarise(avg_sat = mean(patient_satisfaction, na.rm = TRUE)) %>% 
  slice_max(avg_sat, n = 1)

hospital_dept %>%
  drop_na(monthly_visits) %>%
  group_by(department_type) %>%
  summarise(avg_visits = mean(monthly_visits))


# ==============================================================
# Part 3: Distribution Analysis
# ==============================================================

quantile(hospital_dept$length_of_stay, na.rm = TRUE)

qplot(length_of_stay, data = hospital_dept, geom = "histogram", bins = 20)

qplot(department_type, length_of_stay, data = hospital_dept, geom = "boxplot") +
  labs(title = "Length of Stay by Department Type")

qplot(medical_specialty, patient_satisfaction, data = hospital_dept, geom = "boxplot") +
  labs(title = "Patient Satisfaction by Medical Specialty") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# ==============================================================
# Part 4: Resource Utilization Analysis
# ==============================================================

dept_stats <- hospital_dept %>% 
  group_by(department_type) %>% 
  summarise(total_cost = sum(equipment_cost), avg_staff = mean(staff_count))

qplot(x = staff_count, y = equipment_cost, data = hospital_dept %>% filter(!is.na(staff_count), !is.na(equipment_cost)))

# a
hospital_dept <- hospital_dept %>%
  mutate(efficiency_ratio = monthly_visits / staff_count)

# b
top5_efficiency <- hospital_dept %>%
  arrange(desc(efficiency_ratio)) %>%
  head(5)

ggplot(top5_efficiency, 
       aes(x = reorder(department_name, efficiency_ratio), 
           y = efficiency_ratio)) +
  geom_col() +
  coord_flip()

# c
cor(hospital_dept$efficiency_ratio, 
    hospital_dept$patient_satisfaction, 
    use = "complete.obs")


# ==============================================================
# Part 5: Temporal and Occupancy Analysis
# ==============================================================

# (a)
departments_per_year <- hospital_dept %>%
  count(year_established = year(date_established), name = "department_count") %>%
  arrange(year_established)

print(departments_per_year)

# (b)
beds_over_time <- hospital_dept %>%
  mutate(year_established = year(date_established)) %>%  # Extract year from date
  group_by(year_established) %>%
  summarise(total_beds_added = sum(num_beds, na.rm = TRUE)) %>%
  arrange(year_established) %>% 
  mutate(cumulative_beds = cumsum(total_beds_added))

print(beds_over_time)

# c
qplot(x=year_established, y = cumulative_beds,data=beds_over_time,geom="line")

# (a) 
departments_with_beds <- hospital_dept %>%
  filter(num_beds > 0) %>%
  mutate(potential_patient_days = num_beds * 30 * occupancy_rate)

# (b) 
departments_with_beds <- departments_with_beds %>%
  mutate(actual_patient_days = monthly_visits * length_of_stay)


# (c) 

qplot(potential_patient_days, actual_patient_days, data = departments_with_beds)


# ==============================================================
# Part 6: Advanced Summaries
# ==============================================================

#  a  b
dept_summary <- hospital_dept %>%
  group_by(department_type) %>%
  summarise(
    mean_satisfaction = mean(patient_satisfaction, na.rm = TRUE),
    sd_satisfaction = sd(patient_satisfaction, na.rm = TRUE),
    mean_occupancy = mean(occupancy_rate, na.rm = TRUE),
    sd_occupancy = sd(occupancy_rate, na.rm = TRUE),
    mean_los = mean(length_of_stay, na.rm = TRUE),
    sd_los = sd(length_of_stay, na.rm = TRUE)
  )

# c
knitr::kable(dept_summary, digits = 2, caption = "Department Performance Summary")

# a
corr_data <- hospital_dept %>%
  select(monthly_visits, length_of_stay, patient_satisfaction, occupancy_rate)

corr_matrix <- cor(corr_data, use = "complete.obs")
# b
library(corrplot)
corrplot(corr_matrix)

# c
 "A higher number of patient visits is associated with increased hospital occupancy. Longer hospital stays also contribute to higher occupancy rates."
