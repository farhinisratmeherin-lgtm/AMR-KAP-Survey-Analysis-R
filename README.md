# ⌞Antimicrobial Resistance (AMR) Knowledge, Attitude & Practice (KAP) Analysis in R⌝  

An end-to-end reproducible data cleaning, variable recoding, and statistical scoring pipeline in **R** analyzing parental Knowledge, Attitude, and Practice (KAP) toward pediatric antibiotic use and Antimicrobial Resistance.

*Developed as the capstone project for the **Statistical Data Analysis in R** training program (CHIRAL Bangladesh, December 2026).*

---

### ➤ Study & Dataset Overview
* **Sample Size:** `N = 704` respondents across `62` raw survey variables (`74` total variables after KAP scoring and categorization).
* **Data Wrangling & Quality Control:**
  * Standardized character responses and stripped hidden whitespace/line breaks (`str_squish`) alongside automated missing-value (`NA`) and duplicate diagnostics.
  * Converted sociodemographic variables (`Cols 1–11`) into structured categorical factors.
  * Scored binary Knowledge (`12 items`), Attitude (`10 items`), and Practice (`6 items`) responses (`1` = correct, `0` = incorrect/uncertain) following published KAP criteria (*Scientific Reports*, 2024).
  * Calculated total raw scores, percentage scores, and categorized overall KAP outcomes (`Poor / Moderate / Good` Knowledge; `Negative / Uncertain / Positive` Attitude; `Inappropriate / Appropriate` Practice).

---

### ➤ Tools & R Packages
* **Language:** `R` (`RStudio Project`)
* **Packages:** `tidyverse` (`dplyr`, `stringr`), `skimr`, `janitor`, `readxl`, `openxlsx`

---

### ➤ Repository Structure
* `Assignment.Rproj` — RStudio Project file ensuring reproducible relative file paths.
* `Data/AMR_KAP_No_Code.xlsx` — Raw, uncoded survey dataset (`704` observations, `62` variables).
* `Data/AMR_KAP_Cleaned.xlsx` — Final two-sheet Excel workbook (`Non_coded` cleaned text data and `Coded` scored dataset with `74` variables).
* `Scripts/01_Raw Data_Processing.R` — Complete R script for data inspection, cleaning, factor conversion, KAP scoring, and Excel export.
