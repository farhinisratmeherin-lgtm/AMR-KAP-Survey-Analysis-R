library(tidyverse)
library(readxl)
library(writexl)

# 1. Load the raw dataset & standardize column names
df <- read_excel("AMR_KAP_No_Code.xlsx")
names(df) <- names(df) %>% str_replace_all("’", "'") %>% str_trim()

# 2. Clean text whitespace, thin spaces & en-dashes, then recode according to Islam et al. (2024)
df_coded <- df %>%
  mutate(across(where(is.character), ~ .x %>%
                  str_replace_all("\u2009", "") %>%
                  str_replace_all("–", "-") %>%
                  str_trim()
  )) %>%
  
  # --- SECTION I: SOCIODEMOGRAPHIC VARIABLES (Cols 1-11) ---
  mutate(
    `Parent's age (years)` = case_when(
      `Parent's age (years)` == "<25"   ~ 1,
      `Parent's age (years)` == "25-35" ~ 2,
      `Parent's age (years)` == "36-45" ~ 3,
      `Parent's age (years)` == ">45"   ~ 4
    ),
    `Parent's sex` = case_when(
      `Parent's sex` == "Male"   ~ 1,
      `Parent's sex` == "Female" ~ 2
    ),
    `Parent's education level` = case_when(
      `Parent's education level` == "Primary"       ~ 1,
      `Parent's education level` == "Secondary"     ~ 2,
      `Parent's education level` == "Undergraduate" ~ 3,
      `Parent's education level` == "Postgraduate"  ~ 4
    ),
    `Employment status` = case_when(
      `Employment status` == "Not employed"  ~ 1,
      `Employment status` == "Employed"      ~ 2,
      `Employment status` == "Self employed" ~ 3
    ),
    `Family type` = case_when(
      `Family type` == "Nuclear family"       ~ 1,
      `Family type` == "Single parent family" ~ 2,
      `Family type` == "Extended family"      ~ 3
    ),
    `Your average household income per month (BDT)` = case_when(
      `Your average household income per month (BDT)` == "Low (less than 30000 BDT)"    ~ 1,
      `Your average household income per month (BDT)` == "Middle (less than 50000 BDT)" ~ 2,
      `Your average household income per month (BDT)` == "High (greater than 50000 BDT)" ~ 3
    ),
    `Child's sex` = case_when(
      `Child's sex` == "Male"   ~ 1,
      `Child's sex` == "Female" ~ 2
    ),
    `Child's age (years)` = case_when(
      `Child's age (years)` == "<5"  ~ 1,
      `Child's age (years)` == "5-9" ~ 2,
      `Child's age (years)` == ">10" ~ 3
    ),
    `Number of children` = case_when(
      `Number of children` == "1"    ~ 1,
      `Number of children` == "2"    ~ 2,
      `Number of children` == ">= 3" ~ 3
    ),
    `Who is the leading child caregiver at home?` = case_when(
      `Who is the leading child caregiver at home?` == "Mother"      ~ 1,
      `Who is the leading child caregiver at home?` == "Father"      ~ 2,
      `Who is the leading child caregiver at home?` == "Grandmother" ~ 3,
      `Who is the leading child caregiver at home?` == "Others"      ~ 4
    ),
    `Are grandparents at home involved in treatment decisions when your child is ill?` = case_when(
      `Are grandparents at home involved in treatment decisions when your child is ill?` == "Never"     ~ 0,
      `Are grandparents at home involved in treatment decisions when your child is ill?` == "Sometimes" ~ 1,
      `Are grandparents at home involved in treatment decisions when your child is ill?` == "Often"     ~ 2,
      `Are grandparents at home involved in treatment decisions when your child is ill?` == "Always"    ~ 3
    )
  ) %>%
  
  # --- SECTION II: KNOWLEDGE (Cols 12-23) ---
  mutate(
    across(
      ends_with("(Yes)") & 12:23,
      ~ if_else(.x == "Yes", 1, 0, missing = 0)
    ),
    across(
      ends_with("(No)") & 12:23,
      ~ if_else(.x == "No", 1, 0, missing = 0)
    )
  ) %>%
  
  # --- SECTION III: ATTITUDE (Cols 24-33) ---
  mutate(
    across(
      24:33,
      ~ if_else(.x == "Disagree", 1, 0, missing = 0)
    )
  ) %>%
  
  # --- SECTION IV: PRACTICE (Cols 34-39) ---
  mutate(
    across(
      ends_with("(Yes)") & 34:39,
      ~ if_else(.x == "Yes", 1, 0, missing = 0)
    ),
    across(
      ends_with("(No)") & 34:39,
      ~ if_else(.x == "No", 1, 0, missing = 0)
    )
  ) %>%
  
  # --- CALCULATE TOTAL SCORES, PERCENTAGES & KAP LEVELS ---
  mutate(
    Knowledge_Score = rowSums(across(12:23), na.rm = TRUE),
    Attitude_Score  = rowSums(across(24:33), na.rm = TRUE),
    Practice_Score  = rowSums(across(34:39), na.rm = TRUE),
    
    Knowledge_Pct = (Knowledge_Score / 12) * 100,
    Attitude_Pct  = (Attitude_Score  / 10) * 100,
    Practice_Pct  = (Practice_Score  / 6)  * 100,
    
    Knowledge_Level = case_when(
      Knowledge_Score < 5 ~ "Poor",
      Knowledge_Score < 8 ~ "Moderate",
      TRUE                ~ "Good"
    ),
    Knowledge_Level_Code = case_when(
      Knowledge_Score < 5 ~ 1,
      Knowledge_Score < 8 ~ 2,
      TRUE                ~ 3
    ),
    
    Attitude_Level = case_when(
      Attitude_Pct < 50 ~ "Negative",
      Attitude_Pct < 80 ~ "Uncertain",
      TRUE              ~ "Positive"
    ),
    Attitude_Level_Code = case_when(
      Attitude_Pct < 50 ~ 1,
      Attitude_Pct < 80 ~ 2,
      TRUE              ~ 3
    ),
    
    Practice_Level = if_else(Practice_Pct >= 80, "Appropriate", "Inappropriate"),
    Practice_Level_Code = if_else(Practice_Pct >= 80, 1, 0)
  )

# 3. Verify results against Table 3 of the Nature paper
table(df_coded$Knowledge_Level)
table(df_coded$Attitude_Level)
table(df_coded$Practice_Level)

# 4. Export the final coded dataset in assignment folder D
write_xlsx(df_coded, "AMR_KAP_Coded.xlsx")

# 1. Check if any coded columns have unexpected missing (NA) values
colSums(is.na(df_coded))

# 2. Check frequency counts for Parent's age and Child's age
table(df_coded$`Parent's age (years)`, useNA = "ifany")
table(df_coded$`Child's age (years)`, useNA = "ifany")
