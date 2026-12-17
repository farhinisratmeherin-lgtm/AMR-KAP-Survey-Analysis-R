##1. Install and load packages 
#Installed required packages
#install.packages("tidyverse")
#install.packages("skimr")
#install.packages("janitor")
#install.packages("openxlsx")
#install.packages("readxl")

#Load the required packages
library(tidyverse)
library(skimr)
library(janitor)
library(openxlsx)
library(readxl)

#Import and initial inspection of dataset: AMR KAP NO Code
kap_data <- read_excel("Data/AMR_KAP_No_Code.xlsx")
#setwd("D:/CHIRAL/Assignment")

#Inspect the dataset
dim(kap_data)
ncol(kap_data)
nrow(kap_data)
names(kap_data)
head(kap_data)
tail(kap_data)
head(kap_data, 20)
tail(kap_data, 20)
glimpse(kap_data)
sapply(kap_data, class)
View(kap_data)
summary(kap_data)

#Check frequency of responses 
kap_data %>% 
  count(`Family type`)

##2. Check data quality, identify missing values and duplicates
#Generate a detailed summary of the dataset  
skim(kap_data)

#Identify Missing Values
is.na(kap_data)
sum(is.na(kap_data))

#Count missing Values in each variable
colSums(is.na(kap_data))

#Calculate percentage of missing values
colMeans(is.na(kap_data)) * 100

#Count missing values for each participant
missing_by_row <- rowSums(is.na(kap_data))

#Check the distribution of missing values
table(missing_by_row)

#Count participants with at least one missing value
sum(missing_by_row > 0)

#Extract participants with incomplete questionnaire responses
incomplete_responses <- kap_data %>%
  filter(missing_by_row > 0)

#Examine their demographic information
incomplete_responses %>%
  select(1:5) %>%
  head(10)

#Identify and count duplicate records 
sum(duplicated(kap_data))
  
##3. Data cleaning and standardization
# Check unique values across all character variables at once
kap_data %>%
  select(where(is.character)) %>%
  lapply(unique)

# Remove extra spaces and line breaks from character variables
kap_clean <- kap_data %>%
  mutate(
    across(
      where(is.character),
      str_squish
    )
  )

##4. Data transformation
#Check the structure of the cleaned data
str(kap_clean)

# Convert categorical variables into factors
kap_clean <- kap_clean %>%
  mutate(across(1:11, as.factor))

# Check updated variable types
str(kap_clean)

##5. Prepare KAP variables for statistical analysis
# Create a new Excel workbook
wb <- createWorkbook()

# Create Non coded sheet
addWorksheet(wb, "Non_coded")

# Write original cleaned data into Non_coded sheet
writeData(wb, "Non_coded", kap_clean)

# Save the workbook in the data folder
saveWorkbook(wb, "Data/AMR_KAP_Cleaned.xlsx", overwrite = TRUE)

#Create coded datasheet
kap_coded <- kap_clean

# Display questionnaire variable names
names(kap_coded)[12:23]  # Knowledge level questions (12 items)
names(kap_coded)[24:33]  # Attitude level questions (10 items)
names(kap_coded)[34:39]  # Practice level questions (6 items)

# Define expected answers for knowledge questions (12 items: cols 12-23)
knowledge_answers <- c(
  "Yes", "Yes", "Yes", "No", "No", "Yes",
  "No", "Yes", "Yes", "Yes", "Yes", "Yes"
)

# Define expected answers for attitude questions (10 items: cols 24-33)
attitude_answers <- c(
  "Disagree", "Disagree", "Disagree", "Disagree", "Disagree",
  "Disagree", "Disagree", "Disagree", "Disagree", "Disagree"
)

# Define expected answers for practice questions (6 items: cols 34-39)
practice_answers <- c(
  "No", "Yes", "Yes", "No", "No", "Yes"
)

# Code knowledge responses (12 items: columns 12 to 23)
for (i in 1:12) {
  kap_coded[[i + 11]] <- case_when(
    is.na(kap_clean[[i + 11]]) ~ NA_integer_,
    as.character(kap_clean[[i + 11]]) == knowledge_answers[i] ~ 1L,
    TRUE ~ 0L
  )
}

# Code attitude responses (10 items: columns 24 to 33)
for (i in 1:10) {
  kap_coded[[i + 23]] <- case_when(
    is.na(kap_clean[[i + 23]]) ~ NA_integer_,
    as.character(kap_clean[[i + 23]]) == attitude_answers[i] ~ 1L,
    TRUE ~ 0L
  )
}

# Code practice responses (6 items: columns 34 to 39)
for (i in 1:6) {
  kap_coded[[i + 33]] <- case_when(
    is.na(kap_clean[[i + 33]]) ~ NA_integer_,
    as.character(kap_clean[[i + 33]]) == practice_answers[i] ~ 1L,
    TRUE ~ 0L
  )
}

# Create Coded sheet and write coded data into excel
addWorksheet(wb, "Coded")
writeData(
  wb,
  sheet = "Coded",
  x = kap_coded
)

# Save the final workbook in the data folder
saveWorkbook(wb, "Data/AMR_KAP_Cleaned.xlsx", overwrite = TRUE)

##6. Calculate KAP score
kap_coded <- kap_coded %>%
  mutate(
    # Calculate Knowledge score & percent (columns 12 to 23)
    knowledge_score = if_else(
      if_all(12:23, is.na),
      NA_real_,
      as.numeric(rowSums(across(12:23), na.rm = TRUE))
    ),
    knowledge_answered = rowSums(!is.na(pick(12:23))),
    knowledge_percent = if_else(
      knowledge_answered > 0,
      (knowledge_score / knowledge_answered) * 100,
      NA_real_
    ),
    
    # Calculate Attitude score & percent (columns 24 to 33)
    attitude_score = if_else(
      if_all(24:33, is.na),
      NA_real_,
      as.numeric(rowSums(across(24:33), na.rm = TRUE))
    ),
    attitude_answered = rowSums(!is.na(pick(24:33))),
    attitude_percent = if_else(
      attitude_answered > 0,
      (attitude_score / attitude_answered) * 100,
      NA_real_
    ),
    
    # Calculate Practice score & percent (columns 34 to 39)
    practice_score = if_else(
      if_all(34:39, is.na),
      NA_real_,
      as.numeric(rowSums(across(34:39), na.rm = TRUE))
    ),
    practice_answered = rowSums(!is.na(pick(34:39))),
    practice_percent = if_else(
      practice_answered > 0,
      (practice_score / practice_answered) * 100,
      NA_real_
    )
  )

##7. Create KAP level categories (Following Journal Paper Cutoffs)
# Categorize Knowledge level (0-49% = Poor, 50-79% = Moderate, 80-100% = Good)
kap_coded <- kap_coded %>%
  mutate(
    knowledge_level = case_when(
      is.na(knowledge_percent) ~ NA_integer_,
      knowledge_percent < 50   ~ 1L,
      knowledge_percent < 80   ~ 2L,
      TRUE                     ~ 3L
    )
  )

# Categorize Attitude level (0-49% = Negative, 50-79% = Uncertain, 80-100% = Positive)
kap_coded <- kap_coded %>%
  mutate(
    attitude_level = case_when(
      is.na(attitude_percent) ~ NA_integer_,
      attitude_percent < 50   ~ 1L,
      attitude_percent < 80   ~ 2L,
      TRUE                    ~ 3L
    )
  )

# Categorize Practice level (0-79% = Inappropriate, 80-100% = Appropriate)
kap_coded <- kap_coded %>%
  mutate(
    practice_level = case_when(
      is.na(practice_percent) ~ NA_integer_,
      practice_percent < 80   ~ 1L,
      TRUE                    ~ 2L
    )
  )

# Check Knowledge, Attitude, and Practice coded responses
lapply(kap_coded[12:23], table, useNA = "ifany")
lapply(kap_coded[24:33], table, useNA = "ifany")
lapply(kap_coded[34:39], table, useNA = "ifany")

# Check calculated scores and categories for missing values
kap_coded %>%
  summarise(
    total = n(),
    knowledge_missing       = sum(is.na(knowledge_score)),
    attitude_missing        = sum(is.na(attitude_score)),
    practice_missing        = sum(is.na(practice_score)),
    knowledge_level_missing = sum(is.na(knowledge_level)),
    attitude_level_missing  = sum(is.na(attitude_level)),
    practice_level_missing  = sum(is.na(practice_level))
  )

# Verify counts match Table 3 of the published journal 
table(kap_coded$knowledge_level) # Expected: 1 (Poor)=268, 2 (Mod)=314, 3 (Good)=122
table(kap_coded$attitude_level)  # Expected: 1 (Neg)=122, 2 (Unc)=373, 3 (Pos)=209
table(kap_coded$practice_level)  # Expected: 1 (Inapp)=454, 2 (App)=250

#Update Coded sheet and save final workbook
writeData(wb, sheet = "Coded", x = kap_coded)
saveWorkbook(wb, "Data/AMR_KAP_Cleaned.xlsx", overwrite = TRUE)

