# Libraries
library(truncnorm)
library(writexl)

# To be able to replicate the data
set.seed(123)

# Number of employees
n <- 1000

# Deparments, performance, salary bands, regions, genders variables
departments <- c("Leadership", "Finance", "Operations and production",
                 "Sales", "Marketing", "Human Resources", "Customer Support")

performance_levels <- c("bottom", "average", "top")
salary_bands <- c("T1", "T2", "T3", "T4", "T5")
regions <- c("Milan", "Rome", "Bolzano", "Trento", "Verona")
genders <- c("Male", "Female")

# Ages between 18-65 with 36 mean and sd of 10
age <- round(rtruncnorm(n, a = 18, b = 65, mean = 36, sd = 10))

# We are not using names so we are using initials
initial_first <- sample(LETTERS, n, replace = TRUE)
initial_last <- sample(LETTERS, n, replace = TRUE)

# Gender 50/50
gender <- sample(genders, n, replace = TRUE, prob = c(0.5, 0.5))

# Departament
department <- sample(departments, n, replace = TRUE)
department <- trimws(as.character(department))  

# Performance
performance <- sample(performance_levels, n, replace = TRUE, prob = c(0.2, 0.6, 0.2))

# Region
region <- sample(regions, n, replace = TRUE)

# Salary based per department
department_base <- c(
  "Leadership" = 70000,
  "Finance" = 65000,
  "Operations and production" = 60000,
  "Sales" = 55000,
  "Marketing" = 50000,
  "Human Resources" = 45000,
  "Customer Support" = 40000
)

# Generation of salary
salary <- mapply(function(dep, perf, gen) {
  dep <- as.character(dep)
  base <- department_base[dep]
  
  # Performance bonuses (to guarantee that people with better performance have higher salaries)
  perf_bonus <- ifelse(perf == "top", 1.15, ifelse(perf == "bottom", 0.85, 1))
  
  # Gender inequality in payment
  gender_penalty <- ifelse(gen == "Female", runif(1, 0.90, 0.95), 1)
  
  # Random noise needed
  noise <- rnorm(1, mean = 0, sd = 4000)
  
  round(base * perf_bonus * gender_penalty + noise, -2)
}, department, performance, gender)

# Salary bands
salary_band <- cut(
  salary,
  breaks = quantile(salary, probs = seq(0, 1, length.out = 6), na.rm = TRUE),
  labels = salary_bands,
  include.lowest = TRUE
)

# Tenure
tenure <- round(rtruncnorm(n, a = 0, b = 20, mean = 8, sd = 4), 1)

# If manager
manager <- sample(c("Yes", "No"), n, replace = TRUE, prob = c(0.10, 0.90))

# Hours worked
hours <- sample(c(20, 30, 35, 40), n, replace = TRUE, prob = c(0.05, 0.10, 0.25, 0.60))

# Dataframe
df_excel_HR_Analysis <- data.frame(
  EmployeeID = sample(10000:99999, n, replace = FALSE),
  FirstInitial = initial_first,
  LastInitial = initial_last,
  Gender = gender,
  Age = age,
  Department = department,
  Region = region,
  Performance = performance,
  Salary = salary,
  SalaryBand = salary_band,
  Tenure = tenure,
  Manager = manager,
  Hours = hours
)

# Save as excel document
write_xlsx(df_excel_HR_Analysis, "excel_dashboard.xlsx")


