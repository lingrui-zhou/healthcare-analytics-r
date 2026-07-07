# Hospital Data Cleaning
# Source extracted from the R Markdown report — see docs/02-data-cleaning.html for the full walkthrough with output and plots



# ==============================================================
# Data Description
# ==============================================================

library(readr)
library(tidyverse)

library(dplyr)
library(lubridate)
library(stringr)
library(broom)

# Read the hospital admissions dataset
hospital_data = read_csv("../data/hospital_admissions_messy.csv")

head(hospital_data)


# ==============================================================
# Part 1: Missing Data Analysis
# ==============================================================

nrow(hospital_data)

sum(complete.cases(hospital_data))

nomat=is.na(hospital_data)
class(nomat)

colSums(nomat)

rowSums(nomat)

na_hospital = hospital_data %>% mutate_all(is.na)
na_hospital %>% summarise_all(sum)

table(rowSums(nomat))

have_discharge = hospital_data %>% filter(!is.na(discharge_date))
table(hospital_data$ward, useNA = "ifany")

hospital_data %>% group_by(ward) %>% tally()

urgent_cases1 = hospital_data %>% filter(admission_type %in% c("Emergency", "URGENT"))
urgent_cases2 = hospital_data %>% filter(admission_type == "Emergency" | admission_type == "URGENT")
identical(urgent_cases1, urgent_cases2)

#yes,they are identical


# ==============================================================
# Part 2: Numeric Data Cleaning
# ==============================================================

hospital_data <- hospital_data %>%
  mutate(
    length_of_stay = case_when(
      str_to_lower(length_of_stay) == "eight" ~ 8,
      str_to_lower(length_of_stay) == "seven" ~ 7,
      str_to_lower(length_of_stay) == "six" ~ 6,
      str_to_lower(length_of_stay) == "five" ~ 5,
      str_to_lower(length_of_stay) == "four" ~ 4,
      str_to_lower(length_of_stay) == "three" ~ 3,
      str_to_lower(length_of_stay) == "two" ~ 2,
      str_to_lower(length_of_stay) == "one" ~ 1,
      TRUE ~ as.numeric(length_of_stay)  # Convert other numeric strings to numeric
    )
  )

hospital_data <- hospital_data %>%
  mutate(
    admission_date = ymd(admission_date),
    discharge_date = ymd(discharge_date)
  )

hospital_data <- hospital_data %>%
  mutate(
    length_of_stay = if_else(
      is.na(length_of_stay) & !is.na(discharge_date) & !is.na(admission_date),
      as.numeric(discharge_date - admission_date),
      length_of_stay
    )
  )


summary_by_ward <- hospital_data %>%
  group_by(ward) %>%
  summarise(
    avg_stay = mean(length_of_stay, na.rm = TRUE),
    median_stay = median(length_of_stay, na.rm = TRUE),
    min_stay = min(length_of_stay, na.rm = TRUE),
    max_stay = max(length_of_stay, na.rm = TRUE),
    count = n()
  )

print(summary_by_ward)

hospital_data <- hospital_data %>%
  mutate(
    total_cost = str_replace_all(total_cost, "[$,]", ""),  
    total_cost = as.numeric(total_cost)  
  )

hospital_data %>%
  group_by(admission_type) %>%
  summarise(
    total_cost_sum = sum(total_cost, na.rm = TRUE),
    avg_cost = mean(total_cost, na.rm = TRUE),
    count = n()
  )

ggplot(hospital_data, aes(x = ward, y = total_cost)) + geom_boxplot()


# ==============================================================
# Part 3: Text Standardization
# ==============================================================

# (1) 
before <- table(hospital_data$patient_gender, useNA = "always")
print(before)

# (2) 
clean_data <- hospital_data %>%
  mutate(patient_gender = case_when(
    str_detect(str_to_lower(patient_gender), "^(m|male)$") ~ "M",
    str_detect(str_to_lower(patient_gender), "^(f|female)$") ~ "F"
  ))

# (3) 
after <- table(clean_data$patient_gender, useNA = "always")
print(after)

# (4) 
all_levels <- union(names(before), names(after))
comparison <- data.frame(
  Gender = all_levels,
  Before = as.integer(before[all_levels]),
  After  = as.integer(after[all_levels])
)
comparison[is.na(comparison)] <- 0
print(comparison)

hospital_data <- hospital_data %>%
  mutate(
    ward = str_to_title(ward),
    ward = case_when(
      str_detect(str_to_lower(ward), "cardiac") ~ "Cardiac",
      str_detect(str_to_lower(ward), "surgical") ~ "Surgical",
      str_detect(str_to_lower(ward), "pediatric") ~ "Pediatric",
      str_detect(str_to_lower(ward), "oncology") ~ "Oncology",
      TRUE ~ ward
    )
  )
ward_freq <- hospital_data %>%
  group_by(ward) %>%
  tally()

print(ward_freq)

hospital_data <- hospital_data %>%
  mutate(
    attending_physician = str_to_title(attending_physician),
    attending_physician = if_else(
      !str_starts(attending_physician, "Dr\\."),
      paste("Dr.",attending_physician),
      attending_physician
    )
  )
unique_physicians <- unique(hospital_data$attending_physician)
print(unique_physicians)


# ==============================================================
# Part 4: Visualization and Analysis
# ==============================================================

hospital_data <- hospital_data %>%
  mutate(admission_type = case_when(
    str_detect(str_to_lower(admission_type), "emerg") ~ "Emergency",
    str_detect(str_to_lower(admission_type), "urgent") ~ "Urgent",
    str_detect(str_to_lower(admission_type), "elect") ~ "Elective",
    TRUE ~ "Other"
  ))

print("Cleaned admission_type values:")

print(table(hospital_data$admission_type, useNA = "always"))

ggplot(hospital_data, aes(x = admission_type, y = total_cost)) +
  geom_boxplot(fill = "skyblue") +
  labs(
    title = "Total Cost by Admission Type",
    x = "Admission Type",
    y = "Total Cost"
  ) +
  theme_minimal()

clean_data <- hospital_data %>%
  mutate(
    admission_date = as.Date(parse_date_time(admission_date, orders = c("ymd", "mdy", "dmy", "BdY", "Ymd"))),
    discharge_date = as.Date(parse_date_time(discharge_date, orders = c("ymd", "mdy", "dmy", "BdY", "Ymd")))
  ) %>%
  filter(!is.na(admission_date) & !is.na(discharge_date),
         discharge_date >= admission_date)

stay_days <- clean_data %>%
  rowwise() %>%
  mutate(date = list(seq(admission_date, discharge_date, by = "day"))) %>%
  unnest(date)

occupancy <- stay_days %>%
  count(date, name = "num_patients")

ggplot(occupancy, aes(x = date, y = num_patients)) +
  geom_line(color = "steelblue") +
  geom_point(color = "steelblue") +
  scale_x_date(date_breaks = "1 day", date_labels = "%b %d") +
  labs(
    title = "Daily Hospital Occupancy",
    x = "Date",
    y = "Number of Patients"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# ==============================================================
# Part 5: Creating and Analyzing Subsets
# ==============================================================

# a
emergency_data <- hospital_data %>%
  filter(str_detect(admission_type, fixed("emergency", ignore_case = TRUE)))
nrow(emergency_data)

# b
emergency_data <- emergency_data %>%
  mutate(length_of_stay = as.numeric(length_of_stay))
mean(emergency_data$length_of_stay, na.rm = TRUE)

icu_cases <- hospital_data %>% 
  filter(ward %in% c("ICU", "CCU"))

if(nrow(icu_cases) > 0 && "total_cost" %in% names(icu_cases)) {
  hist(icu_cases$total_cost, breaks = 20,
       main = "ICU/CCU Costs Distribution",
       xlab = "Cost ($)", col = "lightblue")
} else {
  message("No ICU/CCU cases found or missing cost data")
}

if(nrow(icu_cases) > 0 && "length_of_stay" %in% names(icu_cases)) {
  los_numeric <- as.numeric(icu_cases$length_of_stay)
  cat("Length of Stay IQR:", IQR(los_numeric, na.rm = TRUE), "days\n")
} else {
  message("Missing stay duration data")
}

# a
long_medicare <- hospital_data %>%
  filter(str_to_lower(insurance_status) == "medicare" & (length_of_stay) > 5)

nrow(long_medicare)

# b
long_medicare %>%
  count(primary_diagnosis, sort = TRUE) %>%
  head(10)

# c
long_medicare <- long_medicare %>%
  mutate(total_cost = as.numeric(total_cost))

sum(long_medicare$total_cost, na.rm = TRUE)

hospital_data <- hospital_data %>%
  mutate(
    unit_type = str_extract(ward, regex("ICU|CCU|med-surg|surgical|pulmonary|ortho|neuro|cardiac", ignore_case = TRUE))
  )

unit_summary <- hospital_data %>%
  group_by(unit_type) %>%
  summarise(
    num_patients = n(),
    avg_length_of_stay = mean(as.numeric(length_of_stay), na.rm = TRUE) %>% round(1),
    avg_total_cost = mean(as.numeric(total_cost), na.rm = TRUE) %>% round(2),
    readmission_rate = mean(str_to_lower(readmission) %in% c("yes", "y"), na.rm = TRUE) %>% round(3),
    .groups = 'drop'
  ) %>%
  arrange(desc(num_patients))

print(unit_summary)
