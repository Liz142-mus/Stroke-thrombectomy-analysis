#Loading data set
data <- read.csv("Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/INF_00010242_Resubmission_v3.csv")
str(data)
install.packages("tidyverse")
library(dplyr)
# Check which columns are numeric
sapply(data, is.numeric)


# Removing duplicatesand and  Keeping only the first record per CAD_Call_Number based on EPR_Order_ID
deduplicated_data <- data %>%
  arrange(CAD_Call_Number, EPR_Order_ID) %>%
  group_by(CAD_Call_Number) %>%
  slice(1) %>%
  ungroup()
# Export to CSV
write.csv(deduplicated_data, "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/deduplicated_data.csv", row.names = FALSE)
unique(data$CAD_Hospital_Desination)
library(dplyr)
# Excluding hospitals outside the North West region 
# List of partial names to match for exclusion
exclude_patterns <- c(
  "James Cook",
  "Royal Stoke",
  "Royal Victoria",
  "Stoke City",
  "Princess Royal"
)

# Applying exclusion

data_filtered <- data %>%
  filter(!Reduce(`|`, lapply(exclude_patterns, function(pat) {
    grepl(pat, CAD_Hospital_Desination, ignore.case = TRUE)
  })))
excluded <- unique(data$CAD_Hospital_Desination[
  Reduce(`|`, lapply(exclude_patterns, function(pat) {
    grepl(pat, data$CAD_Hospital_Desination, ignore.case = TRUE)
  }))
])

print(excluded)
write.csv(data_filtered, "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/cleaned_northwest_data.csv", row.names = FALSE)
library(dplyr)

# Count non-stroke patients in the filtered dataset
non_stroke_count <- data_filtered %>%
  filter(S1Diagnosis != "S" | is.na(S1Diagnosis)) %>%
  summarise(Count = n()) %>%
  pull(Count)

# Filter to keep only stroke patients
stroke_data <- data_filtered %>%
  filter(S1Diagnosis == "S")

# Print number of non-stroke patients
print(paste("Number of non-stroke patients:", non_stroke_count))
stroke_count <- data_filtered %>%
  filter(S1Diagnosis == "S") %>%
  summarise(Count = n()) %>%
  pull(Count)

cat("Number of stroke patients:", stroke_count, "\n")
# Export stroke patients 
write.csv(stroke_data, "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/stroke_patients.csv", row.names = FALSE)

stroke_counts <- stroke_data %>%
  filter(!is.na(S2StrokeType)) %>%
  group_by(S2StrokeType) %>%
  summarise(Count = n())

print(stroke_counts)
ischemic_stroke_patients <- stroke_data %>%
  filter(S2StrokeType == "I")

unique(ischemic_stroke_patients$S2IAI)

table(ischemic_stroke_patients$S2IAI, useNA = "ifany")


write.csv(ischemic_stroke_patients, "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/ischemic_stroke_patients.csv", row.names = FALSE)

# Count ischemic stroke patients
n_ischemic <- nrow(ischemic_stroke_patients)
print(paste("Number of ischemic stroke patients:", n_ischemic))
cat("Number of ischemic stroke patients:", n_ischemic, "\n")

install.packages("naniar")

library(naniar)

# Quick visual overview
vis_miss(ischemic_stroke_patients %>% select(S1OnsetDateTime, S1FirstArrivalDateTime))

# Numeric summary
ischemic_stroke_patients %>%
  summarise(
    Total = n(),
    Missing_Onset = sum(is.na(S1OnsetDateTime)),
    Missing_Arrival = sum(is.na(S1FirstArrivalDateTime))
  )

library(lubridate)
library(stringr)
#Add region to the data set
"Region" %in% colnames(ischemic_stroke_patients)
library(dplyr)
library(stringr)

ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    CAD_Hospital_Desination_clean = str_to_lower(str_trim(CAD_Hospital_Desination))
  )
library(stringr)

# Salford hospitals
Salford_hospitals <- str_to_lower(str_trim(c(
  "Bolton Hospice Bolton Greater",
  "Fairfield General",
  "Macclesfield General",
  "Manchester Royal Infirmary",
  "North Manchester General",
  "Royal Albert Edward Infirmary",
  "Royal Bolton",
  "Royal Oldham",
  "Salford Royal",
  "Stepping Hill",
  "Trafford General",
  "Tameside General",
  "Wythenshawe"
)))

# Walton hospitals
Walton_hospitals <- str_to_lower(str_trim(c(
  "Aintree University",
  "Airedale",
  "Alder Hey",
  "Arrowe Park",
  "Bangor Hospital Bangor Gwynedd",
  "Broadgreen Hospital Liverpool",
  "Clatterbridge Hospital Wirral",
  "Countess of Chester",
  "Leighton",
  "Liverpool Heart and Chest Hosp",
  "Maelor General Hospital Wrexha",
  "Royal Liverpool University",
  "Southport District General",
  "Southport General Infirmary",
  "Trinity Hospice Blackpool Lanc",
  "Walton Hospital Liverpool Mers",
  "Walton Neuro Centre Liverpool",
  "Warrington",
  "Whiston"
)))

# Preston hospitals
Preston_hospitals <- str_to_lower(str_trim(c(
  "Blackpool Victoria",
  "Burnley General Hospital",
  "Chorley and South Ribble District",
  "Cumberland Infirmary",
  "Eden Valley Hospice Carlisle",
  "Furness General",
  "Ormskirk and District General",
  "Rochdale Infirmary",
  "Royal Blackburn",
  "Royal Lancaster Infirmary",
  "Royal Preston",
  "West Cumberland"
)))
ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    Region = case_when(
      CAD_Hospital_Desination_clean %in% Salford_hospitals ~ "Salford",
      CAD_Hospital_Desination_clean %in% Walton_hospitals ~ "Walton",
      CAD_Hospital_Desination_clean %in% Preston_hospitals ~ "Preston",
      TRUE ~ NA_character_
    )
  )
library(stringr)
Walton_hospitals <- c(
  Walton_hospitals,
  "liverpool heart and chest hospital",
  "southport general infirmary southport",
  "walton neuro centre liverpool"
) %>%
  str_to_lower() %>%
  str_trim() %>%
  unique()
ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    Region = case_when(
      CAD_Hospital_Desination_clean %in% Salford_hospitals ~ "Salford",
      CAD_Hospital_Desination_clean %in% Walton_hospitals ~ "Walton",
      CAD_Hospital_Desination_clean %in% Preston_hospitals ~ "Preston",
      is.na(CAD_Hospital_Desination_clean) ~ "Unknown",
      TRUE ~ Region  # preserve any existing valid Region
    )
  )
ischemic_stroke_patients %>%
  filter(is.na(Region)) %>%
  count(CAD_Hospital_Desination_clean, sort = TRUE)
ischemic_stroke_patients %>%
  filter(is.na(Region)) %>%
  distinct(CAD_Hospital_Desination_clean)

ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    CAD_Hospital_Desination_clean = str_to_lower(str_trim(CAD_Hospital_Desination_clean))
  )
ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    CAD_Hospital_Desination_clean = case_when(
      str_detect(CAD_Hospital_Desination_clean, "southport general infirmary") ~ "southport general infirmary",
      str_detect(CAD_Hospital_Desination_clean, "liverpool heart and chest") ~ "liverpool heart and chest hosp",
      str_detect(CAD_Hospital_Desination_clean, "walton neuro centre") ~ "walton neuro centre liverpool",
      TRUE ~ CAD_Hospital_Desination_clean
    )
  )

ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    Region = case_when(
      CAD_Hospital_Desination_clean %in% Salford_hospitals ~ "Salford",
      CAD_Hospital_Desination_clean %in% Walton_hospitals ~ "Walton",
      CAD_Hospital_Desination_clean %in% Preston_hospitals ~ "Preston",
      TRUE ~ NA_character_
    )
  )
table(ischemic_stroke_patients$Region, useNA = "ifany")
ischemic_stroke_patients <- ischemic_stroke_patients %>%
  filter(!is.na(Region))

colnames(ischemic_stroke_patients)
write.csv(ischemic_stroke_patients, "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/ischemic_stroke_patients_with_region.csv", row.names = FALSE)
library(lubridate)
# Add variables to determine thrombectomy availability based on hospital opening times
ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    ArrivalTime = lubridate::ymd_hms(S1FirstArrivalDateTime),
    ArrivalDate = as.Date(ArrivalTime),
    ArrivalHour = lubridate::hour(ArrivalTime),
    Weekday = weekdays(ArrivalDate),
    IsWeekend = Weekday %in% c("Saturday", "Sunday"),
    CAD_Hospital_Desination_clean = str_to_lower(str_trim(CAD_Hospital_Desination))
  ) %>%
  mutate(
    Within_Operating_Hours = case_when(
      Region == "Walton" ~ TRUE,
      Region == "Preston" & !IsWeekend & ArrivalHour >= 8 & ArrivalHour < 16 ~ TRUE,
      Region == "Salford" & ArrivalDate < as.Date("2022-03-14") & 
        CAD_Hospital_Desination_clean == "salford royal" & ArrivalHour >= 8 & ArrivalHour < 18 ~ TRUE,
      Region == "Salford" & ArrivalDate < as.Date("2022-03-14") & 
        (CAD_Hospital_Desination_clean == "fairfield general" | CAD_Hospital_Desination_clean == "stockport") & 
        ArrivalHour >= 8 & ArrivalHour < 17 ~ TRUE,
      Region == "Salford" & ArrivalDate >= as.Date("2022-03-14") ~ TRUE,
      TRUE ~ FALSE
    )
  )

ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    ArrivalTime = ymd_hms(S1FirstArrivalDateTime),
    OnsetTime = ymd_hms(S1OnsetDateTime),
    Date = as.Date(ArrivalTime),
    Hour = hour(ArrivalTime),
    Weekday = weekdays(Date)
  )
library(dplyr)
library(lubridate)

# Making sure ArrivalTime and OnsetTime are parsed
ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    ArrivalTime = ymd_hms(S1FirstArrivalDateTime),
    OnsetTime = ymd_hms(S1OnsetDateTime),
    TimeToHospital_mins = as.numeric(difftime(ArrivalTime, OnsetTime, units = "mins"))
  )

# Filter patients outside operating hours but eligible (TimeToHospital ≤ 360)
eligible_but_outside <- ischemic_stroke_patients %>%
  filter(
    Within_Operating_Hours == FALSE,
    !is.na(TimeToHospital_mins),
    TimeToHospital_mins <= 360
  )

cat("Number eligible but outside operating hours (including negatives):", nrow(eligible_but_outside), "\n")

# View a few examples
head(eligible_but_outside %>% select(CAD_Call_Number, Region, ArrivalTime, OnsetTime, TimeToHospital_mins))

eligible_but_outside_clean <- ischemic_stroke_patients %>%
  mutate(
    ArrivalTime = ymd_hms(S1FirstArrivalDateTime),
    OnsetTime = ymd_hms(S1OnsetDateTime),
    TimeToHospital_mins = as.numeric(difftime(ArrivalTime, OnsetTime, units = "mins"))
  ) %>%
  filter(
    Within_Operating_Hours == FALSE,
    !is.na(TimeToHospital_mins),
    TimeToHospital_mins >= 0,        # Exclude negative times
    TimeToHospital_mins <= 360       # Within 6 hours
  )

cat("Number eligible but outside operating hours and within 6 hours:", nrow(eligible_but_outside_clean), "\n")

head(eligible_but_outside_clean %>% select(CAD_Call_Number, Region, ArrivalTime, OnsetTime, TimeToHospital_mins))
write.csv(eligible_but_outside_clean, 
          "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/eligible_but_outside_operating_hours.csv", 
          row.names = FALSE)
library(dplyr)
library(lubridate)

ischemic_stroke_patients <- ischemic_stroke_patients %>%
  mutate(
    ArrivalTime = ymd_hms(S1FirstArrivalDateTime),
    OnsetTime = ymd_hms(S1OnsetDateTime),
    TimeToHospital_mins = as.numeric(difftime(ArrivalTime, OnsetTime, units = "mins"))
  )

within_operating_hours <- ischemic_stroke_patients %>%
  filter(Within_Operating_Hours == TRUE)

write.csv(within_operating_hours, 
          "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/within_operating_hours_full.csv", 
          row.names = FALSE)
neg_count <- within_operating_hours %>%
  filter(TimeToHospital_mins < 0) %>%
  summarise(Count = n()) %>%
  pull(Count)

cat("Number of patients within operating hours with negative time:", neg_count, "\n")
library(dplyr)
#Check how removing negatives affects eligibility
count_non_negative_within_6hrs <- within_operating_hours %>%
  filter(
    TimeToHospital_mins >= 0,
    TimeToHospital_mins <= 360
  ) %>%
  summarise(Count = n()) %>%
  pull(Count)

cat("Number of patients within operating hours with non-negative arrival times within 6 hours:", count_non_negative_within_6hrs, "\n")
eligible_including_negatives <- within_operating_hours %>%
  filter(TimeToHospital_mins <= 360) %>%
  summarise(Count = n()) %>%
  pull(Count)
eligible_excluding_negatives <- within_operating_hours %>%
  filter(TimeToHospital_mins >= 0, TimeToHospital_mins <= 360) %>%
  summarise(Count = n()) %>%
  pull(Count)
cat("Eligible patients including negatives:", eligible_including_negatives, "\n")
cat("Eligible patients excluding negatives:", eligible_excluding_negatives, "\n")
difference <- eligible_including_negatives - eligible_excluding_negatives
percent_change <- difference / eligible_including_negatives * 100

cat("Difference in counts:", difference, "\n")
cat("Percentage change:", round(percent_change, 2), "%\n")
within_6hrs_clean <- within_operating_hours %>%
  filter(TimeToHospital_mins >= 0, TimeToHospital_mins <= 360)

write.csv(within_6hrs_clean, 
          "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/within_6hrs_clean.csv", 
          row.names = FALSE)
ischemic_stroke_patients %>% 
  select(OnsetTime, ArrivalTime, TimeToHospital_mins) %>% 
  slice_head(n = 10)


#Dealing with missingness
library(dplyr)
library(naniar)
library(ggplot2)
library(tidyr)


# Step 1 — Standardise NAs in character columns only (empty, " ", "NULL" -> NA)

within_6hrs_clean <- within_6hrs_clean %>%
  mutate(across(
    where(is.character),
    ~ {
      x <- trimws(.)               # Trim whitespace
      x[x == ""] <- NA            # Replace empty strings with NA
      x[x == "NULL"] <- NA        # Replace "NULL" strings with NA
      x[x == " "] <- NA           # Replace single space with NA
      x
    }
  ))

# Step 2 — Special handling for S2A1 (treat all NA as "N" for no)

within_6hrs_clean <- within_6hrs_clean %>%
  mutate(S2IAI = ifelse(is.na(S2IAI), "N", S2IAI))


# Step 3 — Visualise missingness BEFORE any further changes
# -------------------
vis_miss(within_6hrs_clean) +
  ggtitle("Missingness Pattern (Before further coding)")

gg_miss_upset(within_6hrs_clean)

library(tidyr)

missing_summary <- within_6hrs_clean %>%
  summarise(across(everything(), ~ mean(is.na(.)) * 100)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "percent_missing") %>%
  arrange(desc(percent_missing))
print(missing_summary)

#missingness for variables to be used only 
library(dplyr)
library(naniar)
library(ggplot2)
library(tidyr)

# Step 1: chosen variables 
analysis_vars <- c(
  "EPR_Stroke_SI_Face",
  "EPR_Stroke_SI_Arms",
  "EPR_Stroke_SI_Speech",
  "EPR_Obs_AVPU",
  "EPR_Obs_BP_Systolic",
  "EPR_Obs_BM",
  "S1AgeOnArrival",
  "S1Gender",
  "S1Ethnicity",
  "S2Thrombolysis",
  "Region",
  "TimeToHospital_mins",
  "CAD_Hospital_Desination_clean",
  "S2IAI"
)

missing_summary_before <- within_6hrs_clean %>%
  summarise(across(all_of(analysis_vars), ~ sum(is.na(.) | . == "" | . == " " | . == "NULL", na.rm = TRUE))) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "missing_count")

print(missing_summary_before)

missing_summary_before <- within_6hrs_clean %>%
  summarise(across(all_of(analysis_vars), 
                   ~ sum(is.na(.) | . == "" | . == " " | . == "NULL", na.rm = TRUE))) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "missing_count") %>%
  mutate(
    total_rows = nrow(within_6hrs_clean),
    missing_percent = (missing_count / total_rows) * 100
  )

print(missing_summary_before)
vis_miss(within_6hrs_clean %>% select(all_of(analysis_vars))) +
  ggtitle("Missingness Pattern BEFORE Cleaning")

gg_miss_upset(within_6hrs_clean %>% select(all_of(analysis_vars)))

# Include missingness flags if already created
missing_flags <- paste0(analysis_vars, "_missing")

# Ensure only existing columns included
all_vars <- c(analysis_vars, missing_flags)
all_vars <- all_vars[all_vars %in% names(within_6hrs_clean)]

# Subset dataset
within_6hrs_analysis <- within_6hrs_clean %>%
  select(all_of(all_vars))

# Step 2: Deal with missingness coding on subset
within_6hrs_analysis <- within_6hrs_analysis %>%
  mutate(across(
    all_of(analysis_vars),
    ~ {
      if(is.numeric(.)) {
        # Create missing flag column
        missing_flag_col <- paste0(cur_column(), "_missing")
        within_6hrs_analysis[[missing_flag_col]] <<- ifelse(is.na(.), 1, 0)
        return(.)
      } else if (is.character(.) & cur_column() != "S2IAI") {
        # Replace NA with "missing" for character variables except S2IAI
        return(ifelse(is.na(.), "missing", .))
      } else {
        # Leave S2IAI as is
        return(.)
      }
    }
  ))

# Step 3: Visualize missingness for the analysis subset
vis_miss(within_6hrs_analysis) +
  ggtitle("Missingness Pattern for Selected Variables")

gg_miss_upset(within_6hrs_analysis)

# Optional: Print summary % missing for selected variables
missing_summary_subset <- within_6hrs_analysis %>%
  summarise(across(everything(), ~ mean(is.na(.)) * 100)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "percent_missing") %>%
  arrange(desc(percent_missing))

print(missing_summary_subset)

write.csv(within_6hrs_analysis,
          "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/within_6hrs_analysis.csv",
          row.names = FALSE)

table(within_6hrs_analysis$S2IAI, useNA = "ifany")

#Cleaning summaries
summary_table <- data.frame(
  Step = c(
    "Raw dataset",
    "Deduplicated",
    "North West only",
    "Stroke patients only",
    "Ischemic stroke patients",
    "With region identified",
    "Within operating hours (all)",
    "Eligible within hours (≤6 hrs, non-negative)",
    "Eligible outside hours (≤6 hrs, non-negative)",
    "Negative time within hours"
  ),
  Count = c(
    nrow(data),
    nrow(deduplicated_data),
    nrow(data_filtered),
    stroke_count,
    n_ischemic,
    nrow(ischemic_stroke_patients),
    nrow(within_operating_hours),
    count_non_negative_within_6hrs,
    nrow(eligible_but_outside_clean),
    neg_count
  )
)

print(summary_table)
colnames(within_6hrs_clean)
#Demographic variables analysis 
# Load necessary package
library(dplyr)
# Check the class of S1AgeOnArrival
class(within_6hrs_clean$S1AgeOnArrival)

# Convert to numeric 
within_6hrs_analysis$S1AgeOnArrival <- as.numeric(as.character(within_6hrs_analysis$S1AgeOnArrival))


# Summary for Age (continuous)
age_summary <- within_6hrs_analysis %>%
  summarise(
    mean_age = mean(S1AgeOnArrival, na.rm = TRUE),
    sd_age = sd(S1AgeOnArrival, na.rm = TRUE),
    median_age = median(S1AgeOnArrival, na.rm = TRUE),
    IQR_age = IQR(S1AgeOnArrival, na.rm = TRUE)
  )

# Summary for Gender (categorical)
gender_summary <- within_6hrs_analysis %>%
  count(S1Gender) %>%
  mutate(percent = n / sum(n) * 100)

# Summary for Ethnicity (categorical)
ethnicity_summary <- within_6hrs_analysis %>%
  count(S1Ethnicity) %>%
  mutate(percent = n / sum(n) * 100)

# Print summaries
print(age_summary)
print(gender_summary)
print(ethnicity_summary)
#Baseline table 
within_6hrs_analysis$S1AgeOnArrival <- as.numeric(within_6hrs_clean$S1AgeOnArrival)
within_6hrs_analysis$S1Gender <- as.factor(within_6hrs_clean$S1Gender)
within_6hrs_analysis$Region <- as.factor(within_6hrs_clean$Region)

ethnicity_labels <- c(
  "A" = "British", "B" = "Irish", "C" = "Any other White background",
  "D" = "White and Black Caribbean", "E" = "White and Black African",
  "F" = "White and Asian", "G" = "Any other mixed background",
  "H" = "Indian", "J" = "Pakistani", "K" = "Bangladeshi",
  "L" = "Any other Asian background", "M" = "Caribbean",
  "N" = "African", "P" = "Any other Black background", "R" = "Chinese",
  "S" = "Any other ethnic group", "Z" = "Not stated", "99" = "Not known"
)

within_6hrs_analysis$Ethnicity_Label <- ethnicity_labels[within_6hrs_analysis$S1Ethnicity]
library(dplyr)

baseline_summary <- within_6hrs_analysis %>%
  summarise(
    Total_N = n(),
    Mean_Age = mean(S1AgeOnArrival, na.rm = TRUE),
    SD_Age = sd(S1AgeOnArrival, na.rm = TRUE)
  )
gender_tab <- within_6hrs_analysis %>%
  count(S1Gender) %>%
  mutate(Percent = round(100 * n / sum(n), 1))

ethnicity_tab <- within_6hrs_analysis %>%
  count(Ethnicity_Label) %>%
  mutate(Percent = round(100 * n / sum(n), 1)) %>%
  arrange(desc(n))

region_tab <- within_6hrs_analysis %>%
  count(Region) %>%
  mutate(Percent = round(100 * n / sum(n), 1)) %>%
  arrange(desc(n))
install.packages("gt")
library(gt)

# Combine categorical tables into one
combined_tab <- bind_rows(
  gender_tab %>% mutate(Variable = "Gender") %>% rename(Category = S1Gender),
  ethnicity_tab %>% mutate(Variable = "Ethnicity") %>% rename(Category = Ethnicity_Label),
  region_tab %>% mutate(Variable = "Region") %>% rename(Category = Region)
)

combined_tab <- bind_rows(
  gender_tab %>% mutate(Variable = "Gender") %>% rename(Category = S1Gender),
  ethnicity_tab %>% mutate(Variable = "Ethnicity") %>% rename(Category = Ethnicity_Label),
  region_tab %>% mutate(Variable = "Region") %>% rename(Category = Region)
) %>%
  select(Variable, Category, n, Percent)

combined_tab

library(dplyr)
library(gt)
# summaries by thrombectomy status 
# Convert thrombectomy indicator to label for clarity
within_6hrs_analysis <- read.csv("Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/within_6hrs_analysis.csv", stringsAsFactors = FALSE)
table(within_6hrs_analysis$S2IAI, useNA = "ifany")


colnames(within_6hrs_analysis)

library(dplyr)
library(tidyr)
library(gt)

#Cleaning thrombectomy column 
within_6hrs_analysis <- within_6hrs_analysis %>%
  mutate(
    thrombectomy_group = case_when(
      S2IAI == "Y" ~ "Yes",
      S2IAI == "N" ~ "No",
      TRUE ~ NA_character_
    ),
    thrombectomy_group = factor(thrombectomy_group, levels = c("Yes", "No"))
  )

colnames(within_6hrs_analysis)


# 2. Age summary
age_summary_by_group <- within_6hrs_analysis %>%
  group_by(thrombectomy_group) %>%
  summarise(
    Count = n(),
    Mean_Age = round(mean(S1AgeOnArrival, na.rm = TRUE), 1),
    SD_Age = round(sd(S1AgeOnArrival, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(
    Variable = "Age (years)",
    Category = "Mean (SD)",
    Percent = paste0(Mean_Age, " ± ", SD_Age)
  ) %>%
  select(Variable, Category, thrombectomy_group, Count, Percent)

# 3. Gender summary
gender_tab <- within_6hrs_analysis %>%
  group_by(thrombectomy_group, S1Gender) %>%
  summarise(Count = n(), .groups = "drop_last") %>%
  group_by(thrombectomy_group) %>%
  mutate(
    Percent = round(100 * Count / sum(Count), 1),
    Variable = "Gender",
    Category = S1Gender,
    Percent = as.character(Percent)
  ) %>%
  select(Variable, Category, thrombectomy_group, Count, Percent)

# 4. Ethnicity labels and summary with simplified ethnicity groups
ethnicity_labels <- c(
  "A" = "British", "B" = "Irish", "C" = "Any other White background",
  "D" = "White and Black Caribbean", "E" = "White and Black African",
  "F" = "White and Asian", "G" = "Any other mixed background",
  "H" = "Indian", "J" = "Pakistani", "K" = "Bangladeshi",
  "L" = "Any other Asian background", "M" = "Caribbean",
  "N" = "African", "P" = "Any other Black background", "R" = "Chinese",
  "S" = "Any other ethnic group", "Z" = "Not stated", "99" = "Not known"
)

within_6hrs_analysis <- within_6hrs_analysis %>%
  mutate(Ethnicity_Label = ethnicity_labels[S1Ethnicity])

ethnicity_tab <- within_6hrs_analysis %>%
  group_by(thrombectomy_group, Ethnicity_Label) %>%
  summarise(Count = n(), .groups = "drop_last") %>%
  group_by(thrombectomy_group) %>%
  mutate(
    Percent = round(100 * Count / sum(Count), 1),
    Variable = "Ethnicity",
    Category = Ethnicity_Label,
    Percent = as.character(Percent)
  ) %>%
  select(Variable, Category, thrombectomy_group, Count, Percent)

# 5. Region summary
region_tab <- within_6hrs_analysis %>%
  group_by(thrombectomy_group, Region) %>%
  summarise(Count = n(), .groups = "drop_last") %>%
  group_by(thrombectomy_group) %>%
  mutate(
    Percent = round(100 * Count / sum(Count), 1),
    Variable = "Region",
    Category = Region,
    Percent = as.character(Percent)
  ) %>%
  select(Variable, Category, thrombectomy_group, Count, Percent)

# 6. Combine all summaries
combined_tab <- bind_rows(
  age_summary_by_group,
  gender_tab,
  ethnicity_tab,
  region_tab
)

# 7. Pivot to wide format (this produces Yes_Count, No_Count, etc.)
final_table <- combined_tab %>%
  pivot_wider(
    names_from = thrombectomy_group,
    values_from = c(Count, Percent),
    names_glue = "{thrombectomy_group}_{.value}"
  )

# 8. Create GT table
final_table %>%
  gt() %>%
  tab_header(title = "Baseline Characteristics by Thrombectomy Status") %>%
  cols_label(
    Variable = "Variable",
    Category = "Category",
    Yes_Count = "Yes (n)",
    Yes_Percent = "Yes (%)",
    No_Count = "No (n)",
    No_Percent = "No (%)"
  ) %>%
  sub_missing(everything(), missing_text = "-") %>%
  opt_table_lines(extent = "none") %>%
  tab_options(
    table.font.size = "sm",
    heading.title.font.size = 16,
    heading.align = "left",
    data_row.padding = px(4),
    column_labels.font.weight = "bold"
  )

# Create a copy so we don't overwrite the original
within_6hrs_analysis_missing_flags <- within_6hrs_analysis

# Creating missingness flag columns for numeric variables
within_6hrs_analysis_missing_flags <- within_6hrs_analysis_missing_flags %>%
  mutate(across(
    where(is.numeric),
    .fns = list(missing = ~ ifelse(is.na(.), 1, 0)),
    .names = "{.col}_missing"
  ))

# catching "missing" strings in character vars:
within_6hrs_analysis_missing_flags <- within_6hrs_analysis_missing_flags %>%
  mutate(across(
    where(is.character),
    .fns = list(missing = ~ ifelse(. == "missing" | is.na(.), 1, 0)),
    .names = "{.col}_missing"
  ))

write.csv(within_6hrs_analysis_missing_flags,
          "Z:/Raw Data/V3 Updated dataset 19 Mar 2025/MSc projects/Elizabeth/within_6hrs_analysis_missing_flags.csv",
          row.names = FALSE)
#missing column for numeric variables
within_6hrs_analysis_missing_flags <- within_6hrs_analysis_missing_flags %>%
  mutate(
    EPR_Obs_BP_Systolic_missing = ifelse(EPR_Obs_BP_Systolic == "missing", 1, 0),
    EPR_Obs_BP_Systolic = as.numeric(ifelse(EPR_Obs_BP_Systolic == "missing", NA, EPR_Obs_BP_Systolic)),
    
    EPR_Obs_BM_missing = ifelse(EPR_Obs_BM == "missing", 1, 0),
    EPR_Obs_BM = as.numeric(ifelse(EPR_Obs_BM == "missing", NA, EPR_Obs_BM))
  )



