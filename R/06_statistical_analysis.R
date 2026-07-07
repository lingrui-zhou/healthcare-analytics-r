# Healthcare Statistical Analysis
# Source extracted from the R Markdown report — see docs/06-statistical-analysis.html for the full walkthrough with output and plots



# ==============================================================
# Part 1: Basic Statistical Analysis
# ==============================================================

healthcare = read_csv("../data/healthcare_costs_large.csv")

healthcare <- read_csv("../data/healthcare_costs.csv")

q1_data <- healthcare %>% 
  filter(admission_month %in% 1:3)

head(q1_data)

cor1 <- cor(q1_data$length_of_stay, q1_data$treatment_cost)
cor2 <- cor(q1_data$length_of_stay, q1_data$treatment_cost, 
           use = "complete.obs")

cat("Basic correlation:", round(cor1, 4), "\n")

cat("Complete obs correlation:", round(cor2, 4), "\n")

dept_data <- healthcare %>% 
  filter(department %in% c("ICU", "Emergency")) %>%
  mutate(treatment_cost = as.numeric(treatment_cost))  
cat("First 3 rows:\n")

print(head(dept_data, 3))

dept_stats <- dept_data %>%
  group_by(department) %>%
  summarise(
    n = n(),
    mean = mean(treatment_cost, na.rm = TRUE) %>% round(),
    median = median(treatment_cost, na.rm = TRUE),
    sd = sd(treatment_cost, na.rm = TRUE) %>% round()
  )

# Statistical test
cost_test <- wilcox.test(treatment_cost ~ department, data = dept_data)

# Visualization
ggplot(dept_data, aes(department, treatment_cost, fill = department)) +
  geom_boxplot(width = 0.5) +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = paste("Treatment Costs by Department\n",
                    "Wilcoxon p =", signif(cost_test$p.value, 3)),
       x = NULL, y = "Cost") +
  theme_minimal() +
  theme(legend.position = "none")

comp_data <- healthcare %>% 
  filter(complication_level %in% c("High", "Low"))

# T-test
t_test <- t.test(length_of_stay ~ complication_level, data = comp_data)

# Wilcoxon test
wilcox_test <- wilcox.test(length_of_stay ~ complication_level, data = comp_data)

# Results
cat("T-test p-value:", t_test$p.value, "\n")

cat("Wilcoxon p-value:", wilcox_test$p.value, "\n")

# Visualization
ggplot(comp_data, aes(complication_level, length_of_stay, fill = complication_level)) +
  geom_boxplot() +
  labs(title = "Length of Stay by Complication Level",
       x = "Complication Level",
       y = "Length of Stay (days)") +
  theme_minimal()


# ==============================================================
# Part 2: Advanced Healthcare Analytics
# ==============================================================

lm_cost <- lm(treatment_cost ~ patient_age * is_emergency, data = healthcare)

summary(lm_cost)

healthcare <- healthcare %>%
  mutate(high_cost = treatment_cost > 10000)  
cost_outcome_table <- with(healthcare, table(
  "Cost Group" = ifelse(high_cost, "High (>$10k)", "Low (≤$10k)"),
  "Outcome" = treatment_outcome
))

chi_result <- chisq.test(cost_outcome_table, simulate.p.value = TRUE)

cat("Contingency Table:\n")

print(cost_outcome_table)

cat("\nChi-square Test Results:\n")

print(chi_result)

healthcare= healthcare %>%
  mutate(high_cost = ifelse(treatment_cost > 10000, "High", "Low"),high_cost = factor(high_cost),
       is_readmitted = as.numeric(is_readmitted))


logit_readmission= glm(is_readmitted ~ high_cost + patient_age,
                       data = healthcare,
                       family = "binomial")

library(broom)
tidy(logit_readmission, conf.int = TRUE, exponentiate = TRUE)

set.seed(123)  
healthcare_sample <- tryCatch({
  healthcare %>% 
    slice_sample(n = 1000)  
}, error = function(e) {
  warning("Sampling failed: ", e$message)
  NULL
})

# Fit logistic regression model to sample data
model_results <- 
  healthcare_sample |>
  glm(
    formula = is_readmitted ~ high_cost + patient_age,
    family = "binomial"
  ) |>
  broom::tidy(
    conf.int = TRUE,
    exponentiate = TRUE
  ) |>
  mutate(
    term = case_match(
      term,
      "(Intercept)" ~ "Intercept",
      "high_costTRUE" ~ "High Cost",
      "patient_age" ~ "Age (years)"
    ),
    across(c(estimate, conf.low, conf.high), ~ round(., 2)),
    p.value = scales::pvalue(p.value),
    .before = 1
  )

model_results
