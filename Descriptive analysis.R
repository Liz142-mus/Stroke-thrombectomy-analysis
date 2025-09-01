
library(dplyr)

library(dplyr)
library(ggplot2)

library(dplyr)
library(ggplot2)

thrombectomy_summary <- within_6hrs_analysis_missing_flags %>%
  group_by(Region) %>%
  summarise(
    Total = n(),
    Thrombectomy_Count = sum(thrombectomy_group == "Yes", na.rm = TRUE),
    Rate = 100 * Thrombectomy_Count / Total,
    .groups = "drop"
  )

ggplot(thrombectomy_summary, aes(x = Region, y = Rate, fill = Region)) +
  geom_col() +
  geom_text(aes(label = paste0(round(Rate, 1), "%")), 
            vjust = -0.5, size = 4) +
  labs(
    title = "Thrombectomy Rate by Region",
    x = "Region",
    y = "Rate (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
library(dplyr)
library(knitr)

thrombectomy_summary <- within_6hrs_analysis_missing_flags %>%
  group_by(Region) %>%
  summarise(
    Total_Patients = n(),
    Thrombectomy_Count = sum(thrombectomy_group == "Yes", na.rm = TRUE),
    Thrombectomy_Rate = round(100 * Thrombectomy_Count / Total_Patients, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(Thrombectomy_Rate))

# Display the table nicely
kable(thrombectomy_summary, 
      col.names = c("Region", "Total Patients", "Thrombectomy Count", "Thrombectomy Rate (%)"), 
      caption = "Summary of Thrombectomy Rates by Region")
library(gt)
library(gt)

library(gt)

thrombectomy_table <- thrombectomy_summary %>%
  gt() %>%
  fmt_number(
    columns = c(Thrombectomy_Rate),
    decimals = 1
  ) %>%
  cols_label(
    Region = "Region",
    Total_Patients = "Total Patients",
    Thrombectomy_Count = "Thrombectomy (Yes)",
    Thrombectomy_Rate = "Thrombectomy Rate (%)"
  ) %>%
  tab_header(
    title = "Thrombectomy Summary by Region"
  )

print(thrombectomy_table)
library(dplyr)
library(gt)
colnames(within_6hrs_analysis_missing_flags)


# Summarize thrombectomy by Ethnicity and Gender
thrombectomy_summary_eth_gender <- within_6hrs_analysis_missing_flags %>%
  group_by(Ethnicity_Grouped, S1Gender) %>%
  summarise(
    Total_Patients = n(),
    Thrombectomy_Count = sum(thrombectomy_group == "Yes", na.rm = TRUE),
    Thrombectomy_Rate = round(100 * Thrombectomy_Count / Total_Patients, 1),
    .groups = "drop"
  ) %>%
  arrange(Ethnicity_Grouped, S1Gender)

# Create a gt table
thrombectomy_eth_gender_table <- thrombectomy_summary_eth_gender %>%
  gt() %>%
  fmt_number(
    columns = c(Thrombectomy_Rate),
    decimals = 1
  ) %>%
  cols_label(
    Ethnicity_Grouped = "Ethnicity",
    S1Gender = "Gender",
    Total_Patients = "Total Patients",
    Thrombectomy_Count = "Thrombectomy (Yes)",
    Thrombectomy_Rate = "Thrombectomy Rate (%)"
  ) %>%
  tab_header(
    title = "Thrombectomy Summary by Ethnicity and Gender"
  )

print(thrombectomy_eth_gender_table)
#Age 
ggplot(within_6hrs_analysis_missing_flags, aes(x = S1AgeOnArrival)) +
  geom_density(fill = "lightgreen", alpha = 0.5) +
  labs(title = "Age Density Plot", x = "Age", y = "Density") +
  theme_minimal()
ggplot(within_6hrs_analysis_missing_flags, aes(x = thrombectomy_group, y = S1AgeOnArrival)) +
  geom_violin(fill = "purple", alpha = 0.6) +
  labs(title = "Age Distribution by Thrombectomy Group", x = "Thrombectomy Group", y = "Age") +
  theme_minimal()
ggplot(within_6hrs_analysis_missing_flags, aes(x = thrombectomy_group, y = S1AgeOnArrival)) +
  geom_jitter(width = 0.2, height = 0, alpha = 0.4) +
  labs(title = "Age by Thrombectomy Outcome", x = "Thrombectomy Group", y = "Age") +
  theme_minimal()
library(dplyr)
age_summary <- within_6hrs_analysis_missing_flags %>%
  group_by(thrombectomy_group) %>%
  summarise(
    mean_age = mean(S1AgeOnArrival, na.rm = TRUE),
    median_age = median(S1AgeOnArrival, na.rm = TRUE),
    sd_age = sd(S1AgeOnArrival, na.rm = TRUE),
    IQR_age = IQR(S1AgeOnArrival, na.rm = TRUE),
    n = n()
  )
print(age_summary)
# Create gt table with formatting
age_summary <- within_6hrs_analysis_missing_flags %>%
  group_by(thrombectomy_group) %>%
  summarise(
    Mean_Age = mean(S1AgeOnArrival, na.rm = TRUE),
    Median_Age = median(S1AgeOnArrival, na.rm = TRUE),
    SD_Age = sd(S1AgeOnArrival, na.rm = TRUE),
    IQR_Age = IQR(S1AgeOnArrival, na.rm = TRUE),
    Count = n()
  )


age_summary_table <- age_summary %>%
  gt() %>%
  fmt_number(
    columns = c(Mean_Age, Median_Age, SD_Age, IQR_Age),
    decimals = 1
  ) %>%
  cols_label(
    thrombectomy_group = "Thrombectomy Group",
    Mean_Age = "Mean Age",
    Median_Age = "Median Age",
    SD_Age = "Std. Dev.",
    IQR_Age = "IQR",
    Count = "Count"
  ) %>%
  tab_header(
    title = "Age Summary by Thrombectomy Group"
  )

# Print the table
print(age_summary_table)
library(dplyr)
library(gt)

# Summary for Systolic Blood Pressure
sbp_summary <- within_6hrs_analysis_missing_flags %>%
  group_by(thrombectomy_group) %>%
  summarise(
    Mean_SBP = mean(EPR_Obs_BP_Systolic, na.rm = TRUE),
    Median_SBP = median(EPR_Obs_BP_Systolic, na.rm = TRUE),
    SD_SBP = sd(EPR_Obs_BP_Systolic, na.rm = TRUE),
    IQR_SBP = IQR(EPR_Obs_BP_Systolic, na.rm = TRUE),
    Count = sum(!is.na(EPR_Obs_BP_Systolic))
  )

sbp_summary_table <- sbp_summary %>%
  gt() %>%
  fmt_number(
    columns = c(Mean_SBP, Median_SBP, SD_SBP, IQR_SBP),
    decimals = 1
  ) %>%
  cols_label(
    thrombectomy_group = "Thrombectomy Group",
    Mean_SBP = "Mean Systolic BP",
    Median_SBP = "Median Systolic BP",
    SD_SBP = "Std. Dev.",
    IQR_SBP = "IQR",
    Count = "Count (Non-missing)"
  ) %>%
  tab_header(
    title = "Systolic Blood Pressure Summary by Thrombectomy Group"
  )

print(sbp_summary_table)


# Summary for Blood Glucose (BM)
bm_summary <- within_6hrs_analysis_missing_flags %>%
  group_by(thrombectomy_group) %>%
  summarise(
    Mean_BM = mean(EPR_Obs_BM, na.rm = TRUE),
    Median_BM = median(EPR_Obs_BM, na.rm = TRUE),
    SD_BM = sd(EPR_Obs_BM, na.rm = TRUE),
    IQR_BM = IQR(EPR_Obs_BM, na.rm = TRUE),
    Count = sum(!is.na(EPR_Obs_BM))
  )

bm_summary_table <- bm_summary %>%
  gt() %>%
  fmt_number(
    columns = c(Mean_BM, Median_BM, SD_BM, IQR_BM),
    decimals = 1
  ) %>%
  cols_label(
    thrombectomy_group = "Thrombectomy Group",
    Mean_BM = "Mean Blood Glucose",
    Median_BM = "Median Blood Glucose",
    SD_BM = "Std. Dev.",
    IQR_BM = "IQR",
    Count = "Count (Non-missing)"
  ) %>%
  tab_header(
    title = "Blood Glucose Summary by Thrombectomy Group"
  )

print(bm_summary_table)
library(dplyr)
library(knitr)

summary_by_region <- within_6hrs_analysis_missing_flags %>%
  group_by(Region) %>%
  summarise(
    Total_Patients = n(),
    Thrombectomy_Count = sum(thrombectomy_group == "Yes", na.rm = TRUE),
    Thrombectomy_Rate = round(100 * Thrombectomy_Count / Total_Patients, 1),
    Thrombolysis_Count = sum(S2Thrombolysis == "Yes", na.rm = TRUE),
    Thrombolysis_Rate = round(100 * Thrombolysis_Count / Total_Patients, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(Thrombectomy_Rate))

kable(summary_by_region, 
      col.names = c("Region", "Total Patients", "Thrombectomy Count", "Thrombectomy Rate (%)",
                    "Thrombolysis Count", "Thrombolysis Rate (%)"),
      caption = "Summary of Thrombectomy and Thrombolysis Rates by Region")
library(dplyr)
library(knitr)

summary_by_region <- within_6hrs_analysis_missing_flags %>%
  group_by(Region) %>%
  summarise(
    Total_Patients = n(),
    Thrombectomy_Count = sum(thrombectomy_group == "Yes", na.rm = TRUE),
    Thrombectomy_Rate = round(100 * Thrombectomy_Count / Total_Patients, 1),
    Thrombolysis_Count = sum(S2Thrombolysis == "Y", na.rm = TRUE),
    Thrombolysis_Rate = round(100 * Thrombolysis_Count / Total_Patients, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(Thrombectomy_Rate))

kable(summary_by_region, 
      col.names = c("Region", "Total Patients", "Thrombectomy Count", "Thrombectomy Rate (%)",
                    "Thrombolysis Count", "Thrombolysis Rate (%)"),
      caption = "Summary of Thrombectomy and Thrombolysis Rates by Region")
library(dplyr)
library(gt)

summary_by_region <- within_6hrs_analysis_missing_flags %>%
  group_by(Region) %>%
  summarise(
    Total_Patients = n(),
    Thrombectomy_Count = sum(thrombectomy_group == "Yes", na.rm = TRUE),
    Thrombectomy_Rate = 100 * Thrombectomy_Count / Total_Patients,
    Thrombolysis_Count = sum(S2Thrombolysis == "Y", na.rm = TRUE),
    Thrombolysis_Rate = 100 * Thrombolysis_Count / Total_Patients,
    .groups = "drop"
  ) %>%
  arrange(desc(Thrombectomy_Rate))

# Create gt table
summary_table <- summary_by_region %>%
  gt() %>%
  fmt_number(
    columns = c(Thrombectomy_Rate, Thrombolysis_Rate),
    decimals = 1
  ) %>%
  cols_label(
    Region = "Region",
    Total_Patients = "Total Patients",
    Thrombectomy_Count = "Thrombectomy (Yes)",
    Thrombectomy_Rate = "Thrombectomy Rate (%)",
    Thrombolysis_Count = "Thrombolysis (Yes)",
    Thrombolysis_Rate = "Thrombolysis Rate (%)"
  ) %>%
  tab_header(
    title = "Thrombectomy and Thrombolysis Rates by Region"
  )

# Print table in RStudio Viewer or R Markdown
summary_table

# To save as HTML:
gtsave(summary_table, "thrombectomy_thrombolysis_summary.html")
library(dplyr)
library(gt)
library(ggplot2)
library(tidyr)

# Summarize rates by region
summary_by_region <- within_6hrs_analysis_missing_flags %>%
  group_by(Region) %>%
  summarise(
    Total_Patients = n(),
    Thrombectomy_Count = sum(thrombectomy_group == "Yes", na.rm = TRUE),
    Thrombectomy_Rate = 100 * Thrombectomy_Count / Total_Patients,
    Thrombolysis_Count = sum(S2Thrombolysis == "Y", na.rm = TRUE),
    Thrombolysis_Rate = 100 * Thrombolysis_Count / Total_Patients,
    .groups = "drop"
  ) %>%
  arrange(desc(Thrombectomy_Rate))

# Create and save gt table
summary_table <- summary_by_region %>%
  gt() %>%
  fmt_number(
    columns = c(Thrombectomy_Rate, Thrombolysis_Rate),
    decimals = 1
  ) %>%
  cols_label(
    Region = "Region",
    Total_Patients = "Total Patients",
    Thrombectomy_Count = "Thrombectomy (Yes)",
    Thrombectomy_Rate = "Thrombectomy Rate (%)",
    Thrombolysis_Count = "Thrombolysis (Yes)",
    Thrombolysis_Rate = "Thrombolysis Rate (%)"
  ) %>%
  tab_header(
    title = "Thrombectomy and Thrombolysis Rates by Region"
  )

print(summary_table)
gtsave(summary_table, "thrombectomy_thrombolysis_summary.html")

# Prepare data for bar plot (long format)
plot_data <- summary_by_region %>%
  select(Region, Thrombectomy_Rate, Thrombolysis_Rate) %>%
  pivot_longer(cols = c(Thrombectomy_Rate, Thrombolysis_Rate),
               names_to = "Treatment",
               values_to = "Rate") %>%
  mutate(Treatment = recode(Treatment,
                            "Thrombectomy_Rate" = "Thrombectomy",
                            "Thrombolysis_Rate" = "Thrombolysis"))

# Plot rates by region
ggplot(plot_data, aes(x = reorder(Region, -Rate), y = Rate, fill = Treatment)) +
  geom_col(position = position_dodge()) +
  geom_text(aes(label = paste0(round(Rate,1), "%")), 
            position = position_dodge(width = 0.9), vjust = -0.3, size = 3) +
  labs(title = "Thrombectomy and Thrombolysis Rates by Region",
       x = "Region",
       y = "Rate (%)",
       fill = "Treatment") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
library(dplyr)
library(gt)
library(tidyr)
library(ggplot2)

# Summarize by Ethnicity and Gender
summary_ethnicity_gender <- within_6hrs_analysis_missing_flags %>%
  group_by(Ethnicity_Grouped, S1Gender) %>%
  summarise(
    Total_Patients = n(),
    Thrombectomy_Count = sum(thrombectomy_group == "Yes", na.rm = TRUE),
    Thrombectomy_Rate = 100 * Thrombectomy_Count / Total_Patients,
    Thrombolysis_Count = sum(S2Thrombolysis == "Y", na.rm = TRUE),
    Thrombolysis_Rate = 100 * Thrombolysis_Count / Total_Patients,
    .groups = "drop"
  ) %>%
  arrange(desc(Thrombectomy_Rate))

# Create gt table for export/view
summary_table_ethnicity_gender <- summary_ethnicity_gender %>%
  gt() %>%
  fmt_number(
    columns = c(Thrombectomy_Rate, Thrombolysis_Rate),
    decimals = 1
  ) %>%
  cols_label(
    Ethnicity_Grouped = "Ethnicity",
    S1Gender = "Gender",
    Total_Patients = "Total Patients",
    Thrombectomy_Count = "Thrombectomy (Yes)",
    Thrombectomy_Rate = "Thrombectomy Rate (%)",
    Thrombolysis_Count = "Thrombolysis (Yes)",
    Thrombolysis_Rate = "Thrombolysis Rate (%)"
  ) %>%
  tab_header(
    title = "Thrombectomy and Thrombolysis Rates by Ethnicity and Gender"
  )

print(summary_table_ethnicity_gender)
# Optionally save to html
# gtsave(summary_table_ethnicity_gender, "summary_ethnicity_gender.html")
ggplot(within_6hrs_analysis_missing_flags, aes(x = TimeToHospital_mins)) +
  geom_histogram(binwidth = 10, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Time to Hospital", x = "Time to Hospital (minutes)", y = "Count") +
  theme_minimal()
ggplot(within_6hrs_analysis_missing_flags, aes(x = TimeToHospital_mins, fill = thrombectomy_group)) +
  geom_density(alpha = 0.5) +
  labs(title = "Density Plot of Time to Hospital by Thrombectomy Group", 
       x = "Time to Hospital (minutes)", y = "Density") +
  theme_minimal()
summary(within_6hrs_clean$TimeToHospital_mins)
summary(within_operating_hours$TimeToHospital_mins)
#Chisquare test
# Step 1: Define categorical variables
categorical_vars <- c("EPR_Stroke_SI_Face", "EPR_Stroke_SI_Arms", 
                      "EPR_Stroke_SI_Speech", "S2Thrombolysis",
                      "S1Gender","Region","EPR_Obs_AVPU","Ethnicity_Grouped")

# Step 2: Make contingency tables
tables_list <- lapply(categorical_vars, function(var) {
  tbl <- table(final_dataset$thrombectomy_group, final_dataset[[var]])
  list(var = var, table = tbl)
})

# Step 3: Check expected counts
tables_info <- lapply(tables_list, function(x) {
  tbl <- x$table
  # Calculate expected counts manually
  expected_counts <- outer(rowSums(tbl), colSums(tbl), FUN = "*") / sum(tbl)
  low_expected <- any(expected_counts < 5)
  list(var = x$var, table = tbl, low_expected = low_expected)
})

# Step 4: Run chi-square or Fisher's exact test
chi_results <- lapply(tables_info, function(x) {
  tbl <- x$table
  if (x$low_expected) {
    test <- fisher.test(tbl, simulate.p.value = TRUE)  # simulate p-value for large tables
    chi_sq <- NA
    df <- NA
    p_val <- test$p.value
    test_used <- "Fisher"
  } else {
    test <- chisq.test(tbl, simulate.p.value = FALSE)
    chi_sq <- as.numeric(test$statistic)
    df <- as.numeric(test$parameter)
    p_val <- test$p.value
    test_used <- "Chi-square"
  }
  data.frame(
    Variable = x$var,
    Test_Used = test_used,
    Chi_Square = chi_sq,
    df = df,
    p_value = p_val,
    Low_Expected_Count = x$low_expected
  )
})

# Step 5: Combine results
chi_results_df <- do.call(rbind, chi_results)
print(chi_results_df)
# Check lengths
length(final_dataset$thrombectomy_group)
sapply(categorical_vars, function(var) length(final_dataset[[var]]))
# Add significance stars
chi_results_df$Significance <- cut(
  chi_results_df$p_value,
  breaks = c(-Inf, 0.001, 0.01, 0.05, Inf),
  labels = c("***", "**", "*", "")
)

# Round numeric columns for readability
chi_results_df$Chi_Square <- round(chi_results_df$Chi_Square, 2)
chi_results_df$p_value <- signif(chi_results_df$p_value, 3)

# Reorder columns if you like
chi_results_df <- chi_results_df[, c("Variable", "Test_Used", "Chi_Square", "df", "p_value", "Significance", "Low_Expected_Count")]

# Print nicely
print(chi_results_df)
# Step 1: Add significance stars
chi_results_df$Significance <- cut(
  chi_results_df$p_value,
  breaks = c(-Inf, 0.001, 0.01, 0.05, Inf),
  labels = c("***", "**", "*", "")
)

# Step 2: Round numeric columns
chi_results_df$Chi_Square <- round(chi_results_df$Chi_Square, 2)
chi_results_df$p_value <- signif(chi_results_df$p_value, 3)

# Step 3: Reorder columns
chi_results_df <- chi_results_df[, c("Variable", "Test_Used", "Chi_Square", "df", "p_value", "Significance", "Low_Expected_Count")]

# Step 4: Print nicely
print(chi_results_df)

library(knitr)

# Optional: replace TRUE/FALSE with Yes/No for readability
chi_results_df$Low_Expected_Count <- ifelse(chi_results_df$Low_Expected_Count, "Yes", "No")

# Replace NA with "-" for Chi-Square and df (Fisher tests)
chi_results_df$Chi_Square <- ifelse(is.na(chi_results_df$Chi_Square), "-", chi_results_df$Chi_Square)
chi_results_df$df <- ifelse(is.na(chi_results_df$df), "-", chi_results_df$df)

# Create the table with kable
kable(
  chi_results_df,
  caption = "Chi-square and Fisher Test Results for Categorical Variables",
  align = "lcccccc", # left for Variable, center for others
  digits = 2
)
# Define your continuous variabEPR_Obs_BP_Systolicles
continuous_vars <- c("S1AgeOnArrival", "EPR_Obs_BP_Systolic", "EPR_Obs_BM", "TimeToHospital_mins")
# Define continuous variables
continuous_vars <- c("S1AgeOnArrival", "EPR_Obs_BP_Systolic", "EPR_Obs_BM", "TimeToHospital_mins")

cont_results <- lapply(continuous_vars, function(var) {
  x <- as.numeric(final_dataset[[var]][final_dataset$thrombectomy_group == "Yes"])
  y <- as.numeric(final_dataset[[var]][final_dataset$thrombectomy_group == "No"])
  
  # Function for Shapiro test with size check
  safe_shapiro <- function(data) {
    if (length(data) >= 3 & length(data) <= 5000) {
      return(shapiro.test(data)$p.value)
    } else {
      return(NA) # Too big for Shapiro
    }
  }
  
  shapiro_x <- safe_shapiro(x)
  shapiro_y <- safe_shapiro(y)
  
  normal_x <- !is.na(shapiro_x) && shapiro_x > 0.05
  normal_y <- !is.na(shapiro_y) && shapiro_y > 0.05
  
  if (normal_x && normal_y) {
    test <- t.test(x, y, var.equal = FALSE)
    test_used <- "t-test"
    stat <- unname(test$statistic)
    p_val <- test$p.value
  } else {
    test <- wilcox.test(x, y)
    test_used <- "Wilcoxon"
    stat <- unname(test$statistic)
    p_val <- test$p.value
  }
  
  data.frame(
    Variable = var,
    Test_Used = test_used,
    Statistic = round(stat, 2),
    p_value = signif(p_val, 3),
    Shapiro_p_Yes = ifelse(is.na(shapiro_x), ">5000 rows", signif(shapiro_x, 3)),
    Shapiro_p_No = ifelse(is.na(shapiro_y), ">5000 rows", signif(shapiro_y, 3))
  )
})

cont_results_df <- do.call(rbind, cont_results)
print(cont_results_df)
# Define continuous variables
continuous_vars <- c("S1AgeOnArrival", "EPR_Obs_BP_Systolic", "EPR_Obs_BM", "TimeToHospital_mins")

# Initialize results list
cont_results <- list()

for (var in continuous_vars) {
  x <- final_dataset[[var]][final_dataset$thrombectomy_group == "Yes"]
  y <- final_dataset[[var]][final_dataset$thrombectomy_group == "No"]
  
  # Check normality for each group (skip if >5000)
  shapiro_x <- if(length(x) <= 5000) shapiro.test(x)$p.value else NA
  shapiro_y <- if(length(y) <= 5000) shapiro.test(y)$p.value else NA
  
  # Decide which test to use
  if ((length(x) > 50 & length(y) > 50) | 
      (is.na(shapiro_x) & is.na(shapiro_y)) | 
      ( (!is.na(shapiro_x) & shapiro_x > 0.05) & (!is.na(shapiro_y) & shapiro_y > 0.05))) {
    test <- t.test(x, y)
    test_used <- "t-test"
    stat <- test$statistic
    p_val <- test$p.value
  } else {
    test <- wilcox.test(x, y)
    test_used <- "Wilcoxon"
    stat <- test$statistic
    p_val <- test$p.value
  }
  
  cont_results[[var]] <- data.frame(
    Variable = var,
    Test_Used = test_used,
    Statistic = round(as.numeric(stat),2),
    p_value = signif(p_val,3),
    Shapiro_p_Yes = ifelse(is.na(shapiro_x), ">5000", signif(shapiro_x,3)),
    Shapiro_p_No = ifelse(is.na(shapiro_y), ">5000", signif(shapiro_y,3))
  )
}

# Combine results
cont_results_df <- do.call(rbind, cont_results)
cont_results_df
library(knitr)
library(dplyr)

# Add significance stars
cont_results_df <- cont_results_df %>%
  mutate(Significance = case_when(
    p_value < 0.001 ~ "***",
    p_value < 0.01  ~ "**",
    p_value < 0.05  ~ "*",
    TRUE            ~ ""
  ))

# Create a publication-ready table
kable(
  cont_results_df,
  caption = "Continuous Variables Compared Between Thrombectomy Groups",
  col.names = c("Variable", "Test Used", "Statistic", "p-value", "Shapiro p (Yes)", "Shapiro p (No)", "Significance"),
  align = c("l", "c", "c", "c", "c", "c", "c")
)
# Continuous missingness indicators
cont_missing_indicators <- c("EPR_Obs_BP_Systolic_missing", "EPR_Obs_BM_missing")

# Categorical variables with "Missing" category
cat_vars <- c("EPR_Stroke_SI_Face", "EPR_Stroke_SI_Arms", "EPR_Stroke_SI_Speech",
              "EPR_Obs_AVPU") 

# Make a copy of the dataset
sensitivity_dataset <- final_dataset

# Remove rows with categorical "Missing"
for (v in cat_vars) {
  sensitivity_dataset <- sensitivity_dataset[sensitivity_dataset[[v]] != "Missing", ]
}

# Remove rows where any continuous indicator is 1
for (v in cont_missing_indicators) {
  sensitivity_dataset <- sensitivity_dataset[sensitivity_dataset[[v]] != 1, ]
}

# Check dimensions
dim(sensitivity_dataset)
head(sensitivity_dataset)


