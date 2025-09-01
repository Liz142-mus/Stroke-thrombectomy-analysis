##Imputing missing continous variables with mean
## Create a copy of  dataset
within_6hrs_imputed <- within_6hrs_analysis_missing_flags

# Variables to impute
vars_to_impute <- c("EPR_Obs_BP_Systolic", "EPR_Obs_BM")

# Loop through and impute with mean
for (v in vars_to_impute) {
  mean_val <- mean(within_6hrs_imputed[[v]], na.rm = TRUE)
  within_6hrs_imputed[[v]][is.na(within_6hrs_imputed[[v]])] <- mean_val
}

# Checking if the imputation worked
colSums(is.na(within_6hrs_imputed[vars_to_impute]))
model <- glm(thrombectomy_group ~
               EPR_Obs_BP_Systolic + EPR_Obs_BP_Systolic_missing +
               EPR_Obs_BM + EPR_Obs_BM_missing +
               S1AgeOnArrival +
               EPR_Stroke_SI_Face +
               EPR_Stroke_SI_Arms +
               EPR_Stroke_SI_Speech +
               EPR_Obs_AVPU +
               S2Thrombolysis +
               Region +
               TimeToHospital_mins +
               CAD_Hospital_Desination_clean +
               Ethnicity_Grouped +
               S1Gender,
             data = within_6hrs_imputed,
             family = binomial()
)
summary(model)


## Checking which variables are causing convergence issues
# List of variables
vars <- c("EPR_Obs_BP_Systolic", "EPR_Obs_BP_Systolic_missing",
          "EPR_Obs_BM", "EPR_Obs_BM_missing",
          "S1AgeOnArrival",
          "EPR_Stroke_SI_Face",
          "EPR_Stroke_SI_Arms",
          "EPR_Stroke_SI_Speech",
          "EPR_Obs_AVPU",
          "S2Thrombolysis",
          "Region",
          "TimeToHospital_mins",
          "CAD_Hospital_Desination_clean",
          "Ethnicity_Grouped",
          "S1Gender")

# Function to test removing 2 variables at a time
library(dplyr)

vars <- c("EPR_Obs_BP_Systolic", "EPR_Obs_BP_Systolic_missing", "EPR_Obs_BM", "EPR_Obs_BM_missing",
          "S1AgeOnArrival", "EPR_Stroke_SI_Face", "EPR_Stroke_SI_Arms", "EPR_Stroke_SI_Speech",
          "EPR_Obs_AVPU", "S2Thrombolysis", "Region", "TimeToHospital_mins",
          "CAD_Hospital_Desination_clean", "Ethnicity_Grouped", "S1Gender")

results <- list()

results <- list()
for(i in 1:(length(vars)-1)) {
  for(j in (i+1):length(vars)) {
    vars_to_use <- vars[!vars %in% c(vars[i], vars[j])]
    formula_text <- paste("thrombectomy_group ~", paste(vars_to_use, collapse = " + "))
    model_try <- try(glm(as.formula(formula_text), data=within_6hrs_imputed, family=binomial()), silent=TRUE)
    
    pair_name <- paste(vars[i], vars[j], sep = "_vs_")
    
    if("try-error" %in% class(model_try)) {
      results[[pair_name]] <- "Error"
    } else {
      conv <- model_try$converged
      results[[pair_name]] <- ifelse(conv, "Converged", "Not converged")
    }
  }
}
# Filter pairs with "Not converged"
not_conv_pairs <- names(results)[results == "Not converged"]

# Split pairs by "_vs_" to get variables separately
var_list <- unlist(strsplit(not_conv_pairs, "_vs_"))

# Count frequency of each variable in "Not converged" pairs
library(dplyr)
var_count <- as.data.frame(table(var_list)) %>%
  arrange(desc(Freq)) %>%
  rename(variable = var_list, count = Freq)

print(var_count)
model_no_BP_AVPU <- glm(
  thrombectomy_group ~ 
    EPR_Obs_BP_Systolic+EPR_Obs_BP_Systolic_missing+
    EPR_Obs_BM + EPR_Obs_BM_missing +
    S1AgeOnArrival +
    S2Thrombolysis +
    Region +
    TimeToHospital_mins +
    CAD_Hospital_Desination_clean +
    Ethnicity_Grouped +
    S1Gender,
  data = within_6hrs_imputed,
  family = binomial()
)

summary(model_no_BP_AVPU)
model_reduced <- glm(thrombectomy_group ~ 
                       S1AgeOnArrival +
                       EPR_Stroke_SI_Face +
                       EPR_Stroke_SI_Arms +
                       EPR_Stroke_SI_Speech +
                       S2Thrombolysis +
                       Region +
                       TimeToHospital_mins +
                       CAD_Hospital_Desination_clean +
                       Ethnicity_Grouped +
                       S1Gender,
                     data = within_6hrs_imputed,
                     family = binomial())

summary(model_reduced)
model_alt <- glm(thrombectomy_group ~ 
                   EPR_Obs_BP_Systolic + 
                   EPR_Obs_BP_Systolic_missing +
                   EPR_Obs_BM + 
                   EPR_Obs_BM_missing +
                   S1AgeOnArrival +
                   S2Thrombolysis +
                   Region +
                   TimeToHospital_mins +
                   CAD_Hospital_Desination_clean +
                   S1Gender,
                 data = within_6hrs_imputed,
                 family = binomial())

summary(model_alt)
model <- glm(thrombectomy_group ~ 
               S1AgeOnArrival + S1Gender + S1Ethnicity + S2Thrombolysis +
               Region + TimeToHospital_mins + CAD_Hospital_Desination_clean + S2IAI,
             data = within_6hrs_imputed,
             family = binomial())

library(dplyr)
library(knitr)
categorical_vars <- c(
  "EPR_Stroke_SI_Face",
  "EPR_Stroke_SI_Arms",
  "EPR_Stroke_SI_Speech",
  "EPR_Obs_AVPU",
  "S2Thrombolysis",
  "Region",
  "CAD_Hospital_Desination_clean",
  "S1Gender",
  "Ethnicity_Grouped"
)

within_6hrs_imputed[categorical_vars] <- 
  lapply(within_6hrs_imputed[categorical_vars], factor)

lapply(categorical_vars, function(var) {
  table(within_6hrs_imputed[[var]], useNA = "ifany")
})
kable(cat_summary)

library(dplyr)
library(tidyr)

cat_summary <- lapply(categorical_vars, function(var) {
  within_6hrs_imputed %>%
    count(!!sym(var)) %>%
    mutate(
      Variable = var,
      Category = as.character(!!sym(var)),  # ensure character
      Percent = round(100 * n / sum(n), 1)
    ) %>%
    rename(Count = n)
}) %>%
  bind_rows() %>%
  select(Variable, Category, Count, Percent) %>%
  arrange(Variable, desc(Count))

#print 
print(cat_summary, n = Inf)
library(dplyr)
library(knitr)

# List of categorical variables
categorical_vars <- c(
  "EPR_Stroke_SI_Face",
  "EPR_Stroke_SI_Arms",
  "EPR_Stroke_SI_Speech",
  "EPR_Obs_AVPU",
  "S2Thrombolysis",
  "Region",
  "CAD_Hospital_Desination_clean",
  "S1Gender",
  "Ethnicity_Grouped"
)

# Generate summary table with counts and percentages
cat_summary <- lapply(categorical_vars, function(var) {
  within_6hrs_imputed %>%
    count(!!sym(var)) %>%
    mutate(
      Variable = var,
      Percent = round(100 * n / sum(n), 1)
    ) %>%
    rename(Category = !!sym(var), Count = n)
}) %>%
  bind_rows() %>%
  select(Variable, Category, Count, Percent) %>%
  arrange(Variable, desc(Count))

# View nicely in console
kable(cat_summary, align = "lrrc", caption = "Categorical Variables Summary")

# Optional: save as CSV
write.csv(cat_summary, "categorical_summary.csv", row.names = FALSE)
library(dplyr)
##Combining categories with few numbers for categorical variables face,arms and speech
# 1. Make a copy of  dataset
final_dataset <- within_6hrs_imputed




# 3. Recode stroke signs to Yes / No / Missing
final_dataset <- final_dataset %>%
  mutate(
    EPR_Stroke_SI_Face = case_when(
      grepl("Yes", EPR_Stroke_SI_Face) ~ "Yes",
      grepl("No", EPR_Stroke_SI_Face) ~ "No",
      TRUE ~ "Missing"
    ),
    EPR_Stroke_SI_Arms = case_when(
      grepl("Yes", EPR_Stroke_SI_Arms) ~ "Yes",
      grepl("No", EPR_Stroke_SI_Arms) ~ "No",
      TRUE ~ "Missing"
    ),
    EPR_Stroke_SI_Speech = case_when(
      grepl("Yes", EPR_Stroke_SI_Speech) ~ "Yes",
      grepl("No", EPR_Stroke_SI_Speech) ~ "No",
      TRUE ~ "Missing"
    ),
    # Recode thrombolysis: NB -> N
    S2Thrombolysis = case_when(
      S2Thrombolysis == "NB" ~ "N",
      S2Thrombolysis == "Y" ~ "Yes",
      S2Thrombolysis == "N" ~ "No",
      TRUE ~ "Missing"
    )
  )

# 4. Convert these variables to factors for analysis
final_dataset <- final_dataset %>%
  mutate(
    EPR_Stroke_SI_Face = factor(EPR_Stroke_SI_Face, levels = c("Yes", "No", "Missing")),
    EPR_Stroke_SI_Arms = factor(EPR_Stroke_SI_Arms, levels = c("Yes", "No", "Missing")),
    EPR_Stroke_SI_Speech = factor(EPR_Stroke_SI_Speech, levels = c("Yes", "No", "Missing")),
    S2Thrombolysis = factor(S2Thrombolysis, levels = c("Yes", "No", "Missing"))
  )

# 5. Check the new simplified table
summary(final_dataset[, c("EPR_Stroke_SI_Face", "EPR_Stroke_SI_Arms", "EPR_Stroke_SI_Speech", "S2Thrombolysis")])
final_dataset <- final_dataset %>%
  mutate(
    S2Thrombolysis = case_when(
      S2Thrombolysis %in% c("Y", "Yes") ~ "Yes",
      S2Thrombolysis %in% c("N", "NB") ~ "No",
      TRUE ~ as.character(S2Thrombolysis)  
    )
  )

final_dataset <- final_dataset %>%
  mutate(S2Thrombolysis = factor(S2Thrombolysis, levels = c("Yes", "No", "Missing")))
final_dataset <- final_dataset %>%
  mutate(
    S2Thrombolysis = case_when(
      S2Thrombolysis %in% c("Y", "Yes") ~ "Yes",
      S2Thrombolysis %in% c("N", "NB") ~ "No",
      TRUE ~ "Missing"
    ),
    S2Thrombolysis = factor(S2Thrombolysis, levels = c("Yes", "No", "Missing"))
  )
final_dataset$S2Thrombolysis <- as.character(final_dataset$S2Thrombolysis)
final_dataset$S2Thrombolysis[final_dataset$S2Thrombolysis == "missing"] <- "N"
final_dataset$S2Thrombolysis <- factor(final_dataset$S2Thrombolysis)
final_dataset$S2Thrombolysis <- as.character(final_dataset$S2Thrombolysis)

# Replace "Missing" with "No"
final_dataset$S2Thrombolysis[final_dataset$S2Thrombolysis == "Missing"] <- "No"

final_dataset$S2Thrombolysis <- factor(final_dataset$S2Thrombolysis)

# Check result
summary(final_dataset[, c("EPR_Stroke_SI_Face", "EPR_Stroke_SI_Arms", 
                          "EPR_Stroke_SI_Speech", "S2Thrombolysis")])
names(final_dataset)

# Install the car package if you haven't already
install.packagessummary(final_dataset$S2Thrombolysis)
colnames(final_dataset)
model <- glm(thrombectomy_group ~ EPR_Stroke_SI_Face +
               EPR_Stroke_SI_Arms +
               EPR_Stroke_SI_Speech +
               EPR_Obs_AVPU +
               EPR_Obs_BP_Systolic +
               EPR_Obs_BP_Systolic_missing +
               EPR_Obs_BM +
               EPR_Obs_BM_missing +
               CAD_Hospital_Desination_clean +
               S1AgeOnArrival +
               S1Gender +
               Ethnicity_Label +
               Region +
               TimeToHospital_mins +
               S2Thrombolysis,
             data = final_dataset,
             family = binomial)

summary(model)
names(final_dataset)
# Show counts for each ethnicity level
table(final_dataset$Ethnicity_Label, useNA = "ifany")
table(final_dataset$S1Ethnicity, useNA = "ifany")
table(within_6hrs_analysis$Ethnicity_Grouped, useNA = "ifany")

#Grouping ethnicities
final_dataset <- final_dataset %>%
  mutate(
    Ethnicity_Grouped = case_when(
      # White
      Ethnicity_Label %in% c("British", "Irish", "Any other White background") ~ "White",
      
      # Asian
      Ethnicity_Label %in% c("Indian", "Pakistani", "Bangladeshi", "Any other Asian background", "Chinese") ~ "Asian",
      
      # Black
      Ethnicity_Label %in% c("Caribbean", "African", "Any other Black background") ~ "Black",
      
      # Mixed/Other
      Ethnicity_Label %in% c("White and Black Caribbean", "White and Black African", 
                             "White and Asian", "Any other mixed background", 
                             "Any other ethnic group") ~ "Mixed/Other",
      
      # Unknown / missing
      Ethnicity_Label %in% c("Not stated", "Not known") ~ "Unknown",
      
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(Ethnicity_Grouped = factor(
    Ethnicity_Grouped,
    levels = c("White", "Asian", "Black", "Mixed/Other", "Unknown")
  ))

table(final_dataset$Ethnicity_Grouped, useNA = "ifany")
model <- glm(thrombectomy_group ~ EPR_Stroke_SI_Face +
               EPR_Stroke_SI_Arms +
               EPR_Stroke_SI_Speech +
               EPR_Obs_AVPU +
               EPR_Obs_BP_Systolic +
               EPR_Obs_BP_Systolic_missing +
               EPR_Obs_BM +
               EPR_Obs_BM_missing +
               S1AgeOnArrival +
               S1Gender +
               Ethnicity_Grouped +
               Region +
               TimeToHospital_mins +
               S2Thrombolysis,
             data = final_dataset,
             family = binomial)

summary(model)
# Create summary table
summary_table <- model %>%
  broom::tidy(conf.int = TRUE, exponentiate = TRUE) %>%  # exponentiate = OR
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(
    OR = estimate,
    CI_lower = conf.low,
    CI_upper = conf.high,
    p_value = p.value
  )
# full_summary tibble
summary_table <- summary_table %>%
  mutate(
    OR = round(OR, 2),
    CI_lower = round(CI_lower, 2),
    CI_upper = round(CI_upper, 2),
    p_value = signif(p_value, 3)  # rounds p-values to 3 significant digits
  )

# View nicely formatted table
print(summary_table, n = nrow(summary_table))


# View table
summary_table
print(n= ...)
# Show all rows of the tibble
print(summary_table, n = nrow(summary_table))


("car")

# Load the car package
library(car)

# Calculate VIFs for your model
vif(model)
# Load necessary package
library(broom)

# Create tidy summary
results <- broom::tidy(model)

# Add odds ratios and 95% CIs
results$OR <- exp(results$estimate)
results$CI_lower <- exp(results$estimate - 1.96 * results$std.error)
results$CI_upper <- exp(results$estimate + 1.96 * results$std.error)

# Select and rename columns
results_table <- results[, c("term", "estimate", "std.error", "statistic", "p.value", "OR", "CI_lower", "CI_upper")]
colnames(results_table) <- c("Predictor", "Estimate", "Std.Error", "z value", "p value", "Adjusted OR", "CI 95% lower", "CI 95% upper")

# View table
results_table
library(dplyr)
library(knitr)
library(dplyr)

report_table <- results_table %>%
  mutate(
    Estimate = round(Estimate, 3),
    Std.Error = round(Std.Error, 3),
    `z value` = round(`z value`, 2),
    `p value` = signif(`p value`, 3),
    `Adjusted OR` = round(`Adjusted OR`, 2),
    `CI 95% lower` = round(`CI 95% lower`, 2),
    `CI 95% upper` = round(`CI 95% upper`, 2)
  )
library(knitr)
kable(report_table, caption = "Multivariable Logistic Regression Results")
# Print nicely
kable(report_table, caption = "Multivariable Logistic Regression Results", 
      align = c("l", "r", "r", "r", "r", "r", "r", "r"), 
      digits = 2)
#random forest model
# Load packages
library(randomForest)
library(pROC)
install.packages("caret")   # Install caret
library(caret)              # Load caret
library(randomForest)

set.seed(123)
rf_model <- randomForest(
  thrombectomy_group ~ EPR_Stroke_SI_Face +
    EPR_Stroke_SI_Arms +
    EPR_Stroke_SI_Speech +
    EPR_Obs_AVPU +
    EPR_Obs_BP_Systolic +
    EPR_Obs_BP_Systolic_missing +
    EPR_Obs_BM +
    EPR_Obs_BM_missing +
    S1AgeOnArrival +
    S1Gender +
    Ethnicity_Grouped +
    Region +
    TimeToHospital_mins +
    S2Thrombolysis,
  data = final_dataset,
  ntree = 500,
  importance = TRUE
)

print(rf_model)

# Get importance scores
var_imp <- importance(rf_model)

# Convert to data frame for easier handling
var_imp_df <- data.frame(
  Variable = rownames(var_imp),
  MeanDecreaseAccuracy = var_imp[, "MeanDecreaseAccuracy"],
  MeanDecreaseGini = var_imp[, "MeanDecreaseGini"]
)

library(dplyr)

# Convert to a data frame if it's still a matrix
var_imp_df <- data.frame(
  Variable = rownames(var_imp),
  MeanDecreaseGini = var_imp[, "MeanDecreaseGini"]
)

# Arrange in descending order of importance
var_imp_df <- var_imp_df %>%
  arrange(desc(MeanDecreaseGini))

print(var_imp_df)

# Extract confusion matrix from the model
cm <- rf_model$confusion[, 1:2]  # exclude the "class.error" column

# Rename rows and columns for clarity
rownames(cm) <- c("Actual No", "Actual Yes")
colnames(cm) <- c("Predicted No", "Predicted Yes")

cm
#Removing missing variables for sensitivity analysis

# 1. Define variables
cont_missing_indicators <- c("EPR_Obs_BP_Systolic_missing", "EPR_Obs_BM_missing")

cat_vars <- c("EPR_Stroke_SI_Face", "EPR_Stroke_SI_Arms", 
              "EPR_Stroke_SI_Speech", "EPR_Obs_AVPU")

# 2. Create a clean sensitivity dataset
sensitivity_dataset <- final_dataset %>%
  # Remove rows where any categorical variable == "Missing"
  filter(if_all(all_of(cat_vars), ~ . != "Missing")) %>%
  # Remove rows where any continuous missingness indicator == 1
  filter(if_all(all_of(cont_missing_indicators), ~ . != 1)) %>%
  # Drop unused factor levels
  droplevels()
#Removing missing from AVPU
table(sensitivity_dataset$EPR_Obs_AVPU, useNA = "ifany")
sensitivity_dataset <- sensitivity_dataset %>%
  filter(EPR_Obs_AVPU != "missing") %>%
  droplevels()
# 3. Check that "Missing" is gone
lapply(sensitivity_dataset[cat_vars], levels)
table(sensitivity_dataset$EPR_Obs_AVPU, useNA = "ifany")

# 4. Fit  logistic regression
model <- glm(
  thrombectomy_group ~ EPR_Stroke_SI_Face +
    EPR_Stroke_SI_Arms +
    EPR_Stroke_SI_Speech +
    EPR_Obs_AVPU +
    EPR_Obs_BP_Systolic +
    EPR_Obs_BM +
    S1AgeOnArrival +
    S1Gender +
    Ethnicity_Grouped +   # use grouped ethnicity
    Region +
    TimeToHospital_mins +
    S2Thrombolysis,
  data = sensitivity_dataset,
  family = binomial
)

summary(model)
# install.packages("broom")
# install.packages("dplyr")

library(broom)
library(dplyr)

# Create summary table
summary_table <- model %>%
  broom::tidy(conf.int = TRUE, exponentiate = TRUE) %>%  # exponentiate = OR
  dplyr::select(term, estimate, conf.low, conf.high, p.value) %>%
  rename(
    OR = estimate,
    CI_lower = conf.low,
    CI_upper = conf.high,
    p_value = p.value
  )

# View table
summary_table

library(randomForest)
library(dplyr)


set.seed(123)
rf_model <- randomForest(
  thrombectomy_group ~ EPR_Stroke_SI_Face +
    EPR_Stroke_SI_Arms +
    EPR_Stroke_SI_Speech +
    EPR_Obs_AVPU +
    EPR_Obs_BP_Systolic +
    EPR_Obs_BP_Systolic_missing +
    EPR_Obs_BM +
    EPR_Obs_BM_missing +
    S1AgeOnArrival +
    S1Gender +
    Ethnicity_Grouped +
    Region +
    TimeToHospital_mins +
    S2Thrombolysis,
  data = sensitivity_dataset,
  ntree = 500,
  importance = TRUE
)

print(rf_model)

# Get importance scores
var_imp <- importance(rf_model)

# Convert to data frame for easier handling
var_imp_df <- data.frame(
  Variable = rownames(var_imp),
  MeanDecreaseAccuracy = var_imp[, "MeanDecreaseAccuracy"],
  MeanDecreaseGini = var_imp[, "MeanDecreaseGini"]
)
# Arrange in descending order of importance
var_imp_df <- var_imp_df %>%
  arrange(desc(MeanDecreaseGini))

print(var_imp_df)





