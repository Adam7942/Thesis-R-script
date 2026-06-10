library(readxl)
library(dplyr)
library(stringr)
library(caret)
library(pROC)
library(epiR)
library(lubridate)
library(stringr)
library(tidyr)
library(janitor)
library(openxlsx)
library(caret)
library(gtsummary)
library(gt)

#read data
alldata <- read_excel("oridata/BK_Respiratoire_SMIT_all_Jan2016_May2025.xlsx")

alldata <- alldata %>%
  mutate(
    nom = str_c(Nom, Prénom, sep = "_")
  )

#data cleaning
alldata_cleaned <- alldata %>%
  #unify the value
  mutate(Materiel = case_when(
    Materiel %in% c("L. broncho-alvé", "MI_BPO, lavage bronchoalv") ~ "BAL",
    Materiel %in% c("Aspiration bron", "Aspiration trac", "MI_BPO, aspiration bronch") ~ "BA",
    Materiel %in% c("Expectoration", "Expectoration i", "Expectoration p", "MI_BPO, expectoration", "MI_BPO, expectoration pos") ~ "EXPT",
    Materiel %in% c("Autre prélèveme", "MI_BPO,", "MI_BPO, Autre") ~ "Others",
    Materiel %in% c("MI_BPO, tubage gastrique", "Tubage gastriqu") ~ "GA",
    TRUE ~ NA_character_)
  ) %>%
  mutate(Auramine = case_when(
    str_detect(Auramine, "suspects") ~ "sus",
    str_detect(Auramine, "POSITIF") ~ "pos",
    str_detect(Auramine, "Négatif") ~ "neg",
    Auramine %in% c("-", "Non effectué") ~ "notest",
    TRUE ~ "others")
  ) %>%
  mutate(Ziehl = case_when(
    str_detect(Ziehl, "POSITIF") ~ "pos",
    str_detect(Ziehl, "suspects") ~ "sus",
    str_detect(Ziehl, "Négatif") ~ "neg",
    Ziehl %in% c("-", "Non effectué") ~ "notest",
    TRUE ~ "others")
  ) %>%
  #change in variable names
  rename(
    liquid =  'Culture liquide MGIT',
    solid = 'Culture solide Coletsos',
    Culture_type = 'Culture',
    sex ='Sexe'
  ) %>%
  mutate(liquid = case_when(
    str_detect(liquid, "Negatif|Négatif|Négative|NEG") ~"neg",
    str_detect(liquid, "Positive|positive|POS") ~ "pos",
    str_detect(liquid, "CC|effectuée") ~ "others",
    is.na(liquid) | str_trim(liquid) == "" ~ "others",
    TRUE ~ "others")
  ) %>%
  mutate(solid = case_when(
    str_detect(solid, "contaminée|liquéfiée|Ininterprétable|Non effectuée") ~ "others",
    str_detect(solid, "Négative") ~ "neg",
    str_detect(solid, "Positive") ~ "pos",
    is.na(solid) | str_trim(liquid) == "" ~ "others",
    TRUE ~ "others")
  ) %>%
  #merge direct test
  mutate(
    direct = case_when(
      Auramine %in% c("pos") | Ziehl %in% c("pos") ~ "pos",
      Auramine %in% c("sus") & Ziehl %in% c("sus") ~ "sus",# change | to &
      Auramine %in% c("sus") & Ziehl %in% c("neg") ~ "sus",
      Auramine %in% c("neg") & Ziehl %in% c("sus") ~ "sus",
      Auramine %in% c("sus") & Ziehl %in% c("others") ~ "sus",
      Auramine %in% c("others") & Ziehl %in% c("sus") ~ "sus",
      Auramine %in% c("sus") & Ziehl %in% c("notest") ~ "sus",
      Auramine %in% c("notest") & Ziehl %in% c("sus") ~ "sus",
      Auramine %in% c("neg") & Ziehl %in% c("neg") ~ "neg",
      Auramine %in% c("notest") & Ziehl %in% c("neg") ~ "neg",
      Auramine %in% c("neg") & Ziehl %in% c("notest") ~ "neg",
      Auramine %in% c("neg") & Ziehl %in% c("others") ~ "neg",
      Auramine %in% c("others") & Ziehl %in% c("neg") ~ "neg",
      TRUE ~ "others"
    ),
    #merge culture test
    culture = case_when(
      liquid %in% c("pos") | solid %in% c("pos") ~ "pos",
      liquid %in% c("neg") & solid %in% c("neg") ~ "neg",
      liquid %in% c("others") & solid %in% c("neg") ~ "neg",
      liquid %in% c("neg") & solid %in% c("others") ~ "neg",
      TRUE ~ "others"
    ),
    #integrated variable
    posall = case_when(
      direct %in% c("pos") | culture %in% c("pos") ~ "pos",
      direct %in% c("sus") ~ "sus",
      direct %in% c("neg") & culture %in% c("neg") ~ "neg",
      direct %in% c("notest") & culture %in% c("neg") ~ "neg",
      direct %in% c("others") & culture %in% c("neg") ~ "neg",
      direct %in% c("neg") & culture %in% c("others") ~ "neg",
      TRUE ~ "others")
  )  %>%
  #age from DDN
  mutate(
    DDN = dmy(DDN),                                      
    age       = floor(interval(DDN, today()) / years(1))       
  )  %>%
  #combine Nom and Prénom with age
  mutate(
    nom_age = str_c(Nom, Prénom, age, sep = "_")
  ) %>%
  #delete variables
  select(-Nom, -Prénom
  )



#Pre-suitability check
# 1. confirm missing value
alldata_cleaned %>%
  summarise(
    n_total = n(),
    across(c(Materiel, direct, culture, posall),
           ~ sum(is.na(.)), .names = "na_{.col}")
  )

# 2. confirm distribution of each variables
alldata_cleaned %>%
  count(Materiel, direct) %>% print(n=Inf)
alldata_cleaned %>%
  count(Materiel, culture)   %>% print(n=Inf)
alldata_cleaned %>%
  count(Materiel, posall, direct, culture)   %>% print(n=Inf)


# date conversion and variables for first sample and 15 days after that.
alldata_arranged <- alldata_cleaned %>%
  # data conversion
  mutate(
    date_prelevement = dmy(`Date prélèvement`)
  ) %>%
  # cleaning the variable
  filter(!is.na(date_prelevement)) %>%
  # group by NIPAPHP and date
  group_by(NIPAPHP) %>%
  arrange(NIPAPHP, date_prelevement) %>%
  # first sample for each patient and date calculation
  mutate(
    first_date = first(date_prelevement),
    days_from_first = as.numeric(date_prelevement - first_date)
  ) %>%
  # variable for first sample and 15 days after that for each patient
  mutate(
    is_first_test = (days_from_first == 0),
    is_15day_window = (days_from_first >= 0 & days_from_first <= 15)
  ) 

# filter the case over 15 days from first test
alldata_filtered <- alldata_arranged %>%
  filter(days_from_first <= 15
  ) %>%
  select(-is_15day_window) %>%
  ungroup()

# result check
cat("number of row of original data:", nrow(alldata_cleaned), "\n")
cat("number of row of filtered data:", nrow(alldata_filtered), "\n")
cat("number of patient:", length(unique(alldata_filtered$NIPAPHP)), "\n")

# number of inspection for each patient
patient_test_count <- alldata_filtered %>%
  group_by(NIPAPHP) %>%
  summarise(
    n_tests = n(),
    first_date = first(date_prelevement),
    dates = paste(sort(unique(date_prelevement)), collapse = ", "),
    days_between = paste(sort(unique(days_from_first)), collapse = ", "),
    .groups = "drop"
  ) %>%
  count(n_tests, name = "n_patients")

print("distribution of number of inspection:")
print(patient_test_count)

# sample check (first 10)
sample_patients <- alldata_filtered %>%
  group_by(NIPAPHP) %>%
  summarise(
    n_tests = n(),
    dates = paste(sort(unique(date_prelevement)), collapse = " | "),
    days_from_first = paste(sort(unique(days_from_first)), collapse = " | "),
    .groups = "drop"
  ) 

print("샘플 환자들의 검사 날짜:")
print(sample_patients)

##############################################################################################
# 1) create flag per patient by ID
pat_id <- alldata_filtered %>%
  group_by(`Num dossier`) %>%
  summarize(
    has_expt   = any(Materiel=="EXPT"),
    has_ga     = any(Materiel=="GA"),
    has_bal    = any(Materiel=="BAL"),
    has_others = any(Materiel=="BA", Materiel=="Others"),
    pos_direct = any(direct=="pos"),
    sus_direct = any(direct=="sus"),
    pos_cult   = any(culture=="pos"),
    pos_all     = any(posall=="pos"),
    neg_direct = any(direct == "neg"), 
    neg_cult   = any(culture == "neg"),
    negall     = any(posall=="neg"),
    # indepent smear results 
    pos_aur    = any(Auramine=="pos"),
    pos_ziehl  = any(Ziehl=="pos"),
    pos_liq    = any(liquid=="pos"),
    pos_sol    = any(solid=="pos"),
    neg_aur    = any(Auramine=="neg"),
    neg_ziehl  = any(Ziehl=="neg"),
    neg_liq    = any(liquid=="neg"),
    neg_sol    = any(solid=="neg"),
    # 각 검사 유형별 통합 결과 변수 (pos > sus > neg > others 순서)
    expt_posall = case_when(
      any(Materiel=="EXPT" & posall=="pos") ~ "pos",
      any(Materiel=="EXPT" & posall=="sus") ~ "sus", 
      any(Materiel=="EXPT" & posall=="neg") ~ "neg",
      any(Materiel=="EXPT") ~ "others",
      TRUE ~ "others"
    ),
    
    ga_posall = case_when(
      any(Materiel=="GA" & posall=="pos") ~ "pos",
      any(Materiel=="GA" & posall=="sus") ~ "sus",
      any(Materiel=="GA" & posall=="neg") ~ "neg", 
      any(Materiel=="GA") ~ "others",
      TRUE ~ "others"
    ),
    
    bal_posall = case_when(
      any(Materiel=="BAL" & posall=="pos") ~ "pos",
      any(Materiel=="BAL" & posall=="sus") ~ "sus",
      any(Materiel=="BAL" & posall=="neg") ~ "neg",
      any(Materiel=="BAL") ~ "others", 
      TRUE ~ "others"
    ),
    
    # direct test results
    expt_direct = case_when(
      any(Materiel=="EXPT" & direct=="pos") ~ "pos",
      any(Materiel=="EXPT" & direct=="sus") ~ "sus",
      any(Materiel=="EXPT" & direct=="neg") ~ "neg",
      any(Materiel=="EXPT") ~ "others",
      TRUE ~ "others"
    ),
    
    ga_direct = case_when(
      any(Materiel=="GA" & direct=="pos") ~ "pos", 
      any(Materiel=="GA" & direct=="sus") ~ "sus",
      any(Materiel=="GA" & direct=="neg") ~ "neg",
      any(Materiel=="GA") ~ "others",
      TRUE ~ "others"
    ),
    
    bal_direct = case_when(
      any(Materiel=="BAL" & direct=="pos") ~ "pos",
      any(Materiel=="BAL" & direct=="sus") ~ "sus", 
      any(Materiel=="BAL" & direct=="neg") ~ "neg",
      any(Materiel=="BAL") ~ "others",
      TRUE ~ "others"
    ),
    
    # culture test results  
    expt_culture = case_when(
      any(Materiel=="EXPT" & culture=="pos") ~ "pos",
      any(Materiel=="EXPT" & culture=="neg") ~ "neg",
      any(Materiel=="EXPT") ~ "others",
      TRUE ~ "others"
    ),
    
    ga_culture = case_when(
      any(Materiel=="GA" & culture=="pos") ~ "pos",
      any(Materiel=="GA" & culture=="neg") ~ "neg", 
      any(Materiel=="GA") ~ "others",
      TRUE ~ "others"
    ),
    
    bal_culture = case_when(
      any(Materiel=="BAL" & culture=="pos") ~ "pos",
      any(Materiel=="BAL" & culture=="neg") ~ "neg",
      any(Materiel=="BAL") ~ "others",
      TRUE ~ "others"
    ),
    
    # others
    age        = first(age),      
    sex        = first(sex),
    nom_age    = first(nom_age),
    date_prelevement = first(`Date prélèvement`),
    .groups = "drop"
  ) %>%
  ungroup()

write.xlsx(pat_id, "output/pat_id.xlsx")


# 3) integrated table
pat_nipaphp_integrated <- alldata_filtered %>%
  group_by(NIPAPHP) %>%
  summarise(
    # 기존 binary 변수들 유지
    has_expt   = any(Materiel=="EXPT"),
    has_ga     = any(Materiel=="GA"),
    has_bal    = any(Materiel=="BAL"),
    has_others = any(Materiel=="BA", Materiel=="Others"),
    pos_direct = any(direct=="pos"),
    pos_cult   = any(culture=="pos"),
    pos_all     = any(posall=="pos"),
    neg_direct = any(direct == "neg"), 
    neg_cult   = any(culture == "neg"),
    neg_all     = any(posall=="neg"),
    
    # 각 검사 유형별 통합 결과 변수 (pos > sus > neg > notest 순서)
    expt_posall = case_when(
      any(Materiel=="EXPT" & posall=="pos") ~ "pos",
      any(Materiel=="EXPT" & posall=="sus") ~ "sus", 
      any(Materiel=="EXPT" & posall=="neg") ~ "neg",
      any(Materiel=="EXPT") ~ "others",
      TRUE ~ "others"
    ),
    
    ga_posall = case_when(
      any(Materiel=="GA" & posall=="pos") ~ "pos",
      any(Materiel=="GA" & posall=="sus") ~ "sus",
      any(Materiel=="GA" & posall=="neg") ~ "neg", 
      any(Materiel=="GA") ~ "others",
      TRUE ~ "others"
    ),
    
    bal_posall = case_when(
      any(Materiel=="BAL" & posall=="pos") ~ "pos",
      any(Materiel=="BAL" & posall=="sus") ~ "sus",
      any(Materiel=="BAL" & posall=="neg") ~ "neg",
      any(Materiel=="BAL") ~ "others", 
      TRUE ~ "others"
    ),
    
    others_posall = case_when(
      any(Materiel=="Others" | Materiel=="BAL" & posall=="pos") ~ "pos",
      any(Materiel=="Others" | Materiel=="BAL"& posall=="sus") ~ "sus",
      any(Materiel=="Others" | Materiel=="BAL"& posall=="neg") ~ "neg",
      any(Materiel=="Others") ~ "others", 
      TRUE ~ "others"
    ),
    
    expt_direct = case_when(
      any(Materiel=="EXPT" & direct=="pos") ~ "pos",
      any(Materiel=="EXPT" & direct=="sus") ~ "sus",
      any(Materiel=="EXPT" & direct=="neg") ~ "neg",
      any(Materiel=="EXPT") ~ "others",
      TRUE ~ "others"
    ),
    
    ga_direct = case_when(
      any(Materiel=="GA" & direct=="pos") ~ "pos", 
      any(Materiel=="GA" & direct=="sus") ~ "sus",
      any(Materiel=="GA" & direct=="neg") ~ "neg",
      any(Materiel=="GA") ~ "others",
      TRUE ~ "others"
    ),
    
    bal_direct = case_when(
      any(Materiel=="BAL" & direct=="pos") ~ "pos",
      any(Materiel=="BAL" & direct=="sus") ~ "sus", 
      any(Materiel=="BAL" & direct=="neg") ~ "neg",
      any(Materiel=="BAL") ~ "others",
      TRUE ~ "others"
    ),
    
    expt_culture = case_when(
      any(Materiel=="EXPT" & culture=="pos") ~ "pos",
      any(Materiel=="EXPT" & culture=="neg") ~ "neg",
      any(Materiel=="EXPT") ~ "others",
      TRUE ~ "others"
    ),
    
    ga_culture = case_when(
      any(Materiel=="GA" & culture=="pos") ~ "pos",
      any(Materiel=="GA" & culture=="neg") ~ "neg", 
      any(Materiel=="GA") ~ "others",
      TRUE ~ "others"
    ),
    
    bal_culture = case_when(
      any(Materiel=="BAL" & culture=="pos") ~ "pos",
      any(Materiel=="BAL" & culture=="neg") ~ "neg",
      any(Materiel=="BAL") ~ "others",
      TRUE ~ "others"
    ),
    
    age        = first(age),      
    sex        = first(sex),
    nom_age    = first(nom_age),
    date_prelevement = first(`Date prélèvement`),
    .groups = "drop"
  ) %>%
  mutate(
    has_expt_ga       = has_expt & has_ga,
    has_expt_bal      = has_expt & has_bal,
    has_ga_bal        = has_ga   & has_bal,
    has_expt_ga_bal   = has_expt & has_ga & has_bal,
  )


write.xlsx(pat_nipaphp_integrated, "output/DF/pat_nipaphp_integrated.xlsx")

# confirmation
pat_nipaphp_integrated %>%
  count(expt_posall, ga_posall, bal_posall) %>%
  print(n = Inf)
################################################################################

library(dplyr)
library(openxlsx)
library(ggplot2)
library(gridExtra)
library(viridis)
library(RColorBrewer)

# =============================================================================
# Demographics
# =============================================================================
cat("데이터 확인 중...\n")
cat("총 환자 수 (NIPAPHP):", length(unique(pat_nipaphp_integrated$NIPAPHP)), "\n")
cat("총 검사 건수:", nrow(pat_nipaphp_integrated), "\n\n")

# =============================================================================
# 1. 기본 테이블들 생성
# =============================================================================

# Table 1: 환자 기본 특성
table1_basic <- pat_nipaphp_integrated %>%
  summarise(
    total_patients = n(),
    age_mean = round(mean(age, na.rm = TRUE), 1),
    age_sd = round(sd(age, na.rm = TRUE), 1),
    age_median = median(age, na.rm = TRUE),
    age_q1 = quantile(age, 0.25, na.rm = TRUE),
    age_q3 = quantile(age, 0.75, na.rm = TRUE),
    age_min = min(age, na.rm = TRUE),
    age_max = max(age, na.rm = TRUE),
    male_n = sum(sex == "M", na.rm = TRUE),
    female_n = sum(sex == "F", na.rm = TRUE)
  ) %>%
  mutate(
    male_pct = round(male_n/total_patients*100, 1),
    female_pct = round(female_n/total_patients*100, 1)
  )

# 나이 그룹별 분석
table1_age_groups <- pat_nipaphp_integrated %>%
  mutate(
    age_group = case_when(
      age < 18 ~ "< 18",
      age >= 18 & age < 65 ~ "18-64",
      age >= 65 ~ "≥ 65",
      TRUE ~ "Unknown"
    )
  ) %>%
  count(age_group) %>%
  mutate(percentage = round(n/sum(n)*100, 1)) %>%
  arrange(factor(age_group, levels = c("< 18", "18-64", "≥ 65", "Unknown")))

#yearly description
# Add year variable to the integrated dataset
# Add year variable to the integrated dataset
pat_nipaphp_integrated <- pat_nipaphp_integrated %>%
  mutate(
    date_prelevement_parsed = dmy(date_prelevement),
    year = year(date_prelevement_parsed)
  )

# Function to create basic characteristics table for a given year
create_yearly_basic_table <- function(data, target_year) {
  yearly_data <- data %>% filter(year == target_year)
  
  if(nrow(yearly_data) == 0) {
    return(data.frame(year = target_year, message = "No data available"))
  }
  
  basic_stats <- yearly_data %>%
    summarise(
      year = target_year,
      total_patients = n(),
      age_mean = round(mean(age, na.rm = TRUE), 1),
      age_sd = round(sd(age, na.rm = TRUE), 1),
      age_median = median(age, na.rm = TRUE),
      age_q1 = quantile(age, 0.25, na.rm = TRUE),
      age_q3 = quantile(age, 0.75, na.rm = TRUE),
      age_min = min(age, na.rm = TRUE),
      age_max = max(age, na.rm = TRUE),
      male_n = sum(sex == "M", na.rm = TRUE),
      female_n = sum(sex == "F", na.rm = TRUE)
    ) %>%
    mutate(
      male_pct = round(male_n/total_patients*100, 1),
      female_pct = round(female_n/total_patients*100, 1)
    )
  
  return(basic_stats)
}

# Function to create age groups table for a given year
create_yearly_age_groups_table <- function(data, target_year) {
  yearly_data <- data %>% filter(year == target_year)
  
  if(nrow(yearly_data) == 0) {
    return(data.frame(year = target_year, age_group = NA, n = 0, percentage = 0))
  }
  
  age_groups <- yearly_data %>%
    mutate(
      age_group = case_when(
        age < 18 ~ "< 18",
        age >= 18 & age < 65 ~ "18-64",
        age >= 65 ~ "≥ 65",
        TRUE ~ "Unknown"
      )
    ) %>%
    count(age_group) %>%
    mutate(
      year = target_year,
      percentage = round(n/sum(n)*100, 1)
    ) %>%
    arrange(factor(age_group, levels = c("< 18", "18-64", "≥ 65", "Unknown"))) %>%
    select(year, age_group, n, percentage)
  
  return(age_groups)
}

# Function to create posall distribution table for a given year (by patient/NIPAPHP)
create_yearly_posall_table <- function(data, target_year) {
  yearly_data <- data %>% filter(year == target_year)
  
  if(nrow(yearly_data) == 0) {
    return(data.frame(year = target_year, posall_status = NA, n = 0, percentage = 0))
  }
  
  # Create patient-level posall status (pos > sus > neg > others priority)
  posall_dist <- yearly_data %>%
    mutate(
      posall_status = case_when(
        pos_all ~ "pos",
        !pos_all & any(c(expt_posall, ga_posall, bal_posall) == "sus") ~ "sus",
        !pos_all & neg_all ~ "neg",
        TRUE ~ "others"
      )
    ) %>%
    count(posall_status) %>%
    mutate(
      year = target_year,
      percentage = round(n/sum(n)*100, 1)
    ) %>%
    arrange(factor(posall_status, levels = c("pos", "sus", "neg", "others"))) %>%
    select(year, posall_status, n, percentage)
  
  return(posall_dist)
}

# Get all available years in the dataset
available_years <- pat_nipaphp_integrated %>%
  filter(!is.na(year)) %>%
  pull(year) %>%
  unique() %>%
  sort()

print("Available years in dataset:")
print(available_years)

# Generate tables for all years using base R instead of map_dfr
all_years_basic <- data.frame()
all_years_age_groups <- data.frame()
all_years_posall <- data.frame()

for(yr in available_years) {
  yearly_basic <- create_yearly_basic_table(pat_nipaphp_integrated, yr)
  yearly_age <- create_yearly_age_groups_table(pat_nipaphp_integrated, yr)
  yearly_posall <- create_yearly_posall_table(pat_nipaphp_integrated, yr)
  
  all_years_basic <- rbind(all_years_basic, yearly_basic)
  all_years_age_groups <- rbind(all_years_age_groups, yearly_age)
  all_years_posall <- rbind(all_years_posall, yearly_posall)
}

# Display results
cat("\n=== BASIC CHARACTERISTICS BY YEAR ===\n")
print(all_years_basic)

cat("\n=== AGE GROUPS BY YEAR ===\n")
print(all_years_age_groups)

cat("\n=== POSALL DISTRIBUTION BY YEAR (BY PATIENT) ===\n")
print(all_years_posall)

# Create a more comprehensive yearly summary table
yearly_comprehensive <- pat_nipaphp_integrated %>%
  filter(!is.na(year)) %>%
  group_by(year) %>%
  summarise(
    # Basic demographics
    total_patients = n(),
    age_mean_sd = paste0(round(mean(age, na.rm = TRUE), 1), " ± ", round(sd(age, na.rm = TRUE), 1)),
    age_median_iqr = paste0(median(age, na.rm = TRUE), " (", 
                            quantile(age, 0.25, na.rm = TRUE), "-", 
                            quantile(age, 0.75, na.rm = TRUE), ")"),
    male_n_pct = paste0(sum(sex == "M", na.rm = TRUE), " (", 
                        round(sum(sex == "M", na.rm = TRUE)/n()*100, 1), "%)"),
    female_n_pct = paste0(sum(sex == "F", na.rm = TRUE), " (", 
                          round(sum(sex == "F", na.rm = TRUE)/n()*100, 1), "%)"),
    
    # Sample types
    expt_n_pct = paste0(sum(has_expt, na.rm = TRUE), " (", 
                        round(sum(has_expt, na.rm = TRUE)/n()*100, 1), "%)"),
    ga_n_pct = paste0(sum(has_ga, na.rm = TRUE), " (", 
                      round(sum(has_ga, na.rm = TRUE)/n()*100, 1), "%)"),
    bal_n_pct = paste0(sum(has_bal, na.rm = TRUE), " (", 
                       round(sum(has_bal, na.rm = TRUE)/n()*100, 1), "%)"),
    
    # Test results
    pos_direct_n_pct = paste0(sum(pos_direct, na.rm = TRUE), " (", 
                              round(sum(pos_direct, na.rm = TRUE)/n()*100, 1), "%)"),
    pos_cult_n_pct = paste0(sum(pos_cult, na.rm = TRUE), " (", 
                            round(sum(pos_cult, na.rm = TRUE)/n()*100, 1), "%)"),
    pos_all_n_pct = paste0(sum(pos_all, na.rm = TRUE), " (", 
                           round(sum(pos_all, na.rm = TRUE)/n()*100, 1), "%)"),
    
    .groups = "drop"
  )

cat("\n=== COMPREHENSIVE YEARLY SUMMARY ===\n")
print(yearly_comprehensive)

# Save all yearly tables to Excel
yearly_tables_list <- list(
  "Basic_Characteristics" = all_years_basic,
  "Age_Groups" = all_years_age_groups,
  "Posall_Distribution" = all_years_posall,
  "Comprehensive_Summary" = yearly_comprehensive
)

write.xlsx(yearly_tables_list, "output/yearly_descriptive_tables.xlsx")

# Create individual year tables (example for 2020-2025)
recent_years <- 2020:2025
for(yr in recent_years) {
  if(yr %in% available_years) {
    cat(paste0("\n=== YEAR ", yr, " DETAILED ANALYSIS ===\n"))
    
    # Basic table for the year
    yearly_basic <- create_yearly_basic_table(pat_nipaphp_integrated, yr)
    cat("Basic characteristics:\n")
    print(yearly_basic)
    
    # Age groups for the year
    yearly_age <- create_yearly_age_groups_table(pat_nipaphp_integrated, yr)
    cat("\nAge groups:\n")
    print(yearly_age)
    
    # Posall distribution for the year (by patient)
    yearly_posall <- create_yearly_posall_table(pat_nipaphp_integrated, yr)
    cat("\nPosall distribution (by patient):\n")
    print(yearly_posall)
    
    # Sample type distribution
    yearly_samples <- pat_nipaphp_integrated %>%
      filter(year == yr) %>%
      summarise(
        year = yr,
        total = n(),
        expt_only = sum(has_expt & !has_ga & !has_bal),
        ga_only = sum(!has_expt & has_ga & !has_bal),
        bal_only = sum(!has_expt & !has_ga & has_bal),
        expt_ga = sum(has_expt & has_ga & !has_bal),
        expt_bal = sum(has_expt & !has_ga & has_bal),
        ga_bal = sum(!has_expt & has_ga & has_bal),
        all_three = sum(has_expt & has_ga & has_bal)
      )
    cat("\nSample type combinations:\n")
    print(yearly_samples)
  }
}

# Create a summary table showing trends across years
yearly_trends <- pat_nipaphp_integrated %>%
  filter(!is.na(year)) %>%
  group_by(year) %>%
  summarise(
    n_patients = n(),
    mean_age = round(mean(age, na.rm = TRUE), 1),
    pct_male = round(sum(sex == "M", na.rm = TRUE)/n()*100, 1),
    pct_expt = round(sum(has_expt)/n()*100, 1),
    pct_ga = round(sum(has_ga)/n()*100, 1),
    pct_bal = round(sum(has_bal)/n()*100, 1),
    pct_pos_direct = round(sum(pos_direct)/n()*100, 1),
    pct_pos_culture = round(sum(pos_cult)/n()*100, 1),
    pct_pos_overall = round(sum(pos_all)/n()*100, 1),
    .groups = "drop"
  ) %>%
  arrange(year)

cat("\n=== TRENDS ACROSS YEARS ===\n")
print(yearly_trends)

# Create a separate posall trends table using patient-level data
posall_yearly_trends <- pat_nipaphp_integrated %>%
  filter(!is.na(year)) %>%
  group_by(year) %>%
  summarise(
    total_patients = n(),
    pos_n = sum(pos_all, na.rm = TRUE),
    sus_n = sum(!pos_all & (expt_posall == "sus" | ga_posall == "sus" | bal_posall == "sus"), na.rm = TRUE),
    neg_n = sum(!pos_all & neg_all, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    others_n = total_patients - pos_n - sus_n - neg_n,
    pos_pct = round(pos_n/total_patients*100, 1),
    sus_pct = round(sus_n/total_patients*100, 1),
    neg_pct = round(neg_n/total_patients*100, 1),
    others_pct = round(others_n/total_patients*100, 1)
  ) %>%
  arrange(year)

cat("\n=== POSALL TRENDS ACROSS YEARS (BY PATIENT) ===\n")
print(posall_yearly_trends)

# Save trends table
yearly_trends_list <- list(
  "Patient_Trends" = yearly_trends,
  "Posall_Trends" = posall_yearly_trends
)

write.xlsx(yearly_trends_list, "output/yearly_trends.xlsx")
# Table 2: 검체 유형별 분포
table2_specimens <- pat_nipaphp_integrated %>%
  summarise(
    total_patients = n(),
    expt_n = sum(has_expt, na.rm = TRUE),
    ga_n = sum(has_ga, na.rm = TRUE),
    bal_n = sum(has_bal, na.rm = TRUE),
    others_n = sum(has_others, na.rm = TRUE)
  ) %>%
  mutate(
    expt_pct = round(expt_n/total_patients*100, 1),
    ga_pct = round(ga_n/total_patients*100, 1),
    bal_pct = round(bal_n/total_patients*100, 1),
    others_pct = round(others_n/total_patients*100, 1)
  )

# 검체 조합 분석
table2_combinations <- pat_nipaphp_integrated %>%
  summarise(
    expt_only = sum(has_expt & !has_ga & !has_bal, na.rm = TRUE),
    ga_only = sum(!has_expt & has_ga & !has_bal, na.rm = TRUE),
    bal_only = sum(!has_expt & !has_ga & has_bal, na.rm = TRUE),
    expt_ga = sum(has_expt_ga & !has_bal, na.rm = TRUE),
    expt_bal = sum(has_expt_bal & !has_ga, na.rm = TRUE),
    ga_bal = sum(has_ga_bal & !has_expt, na.rm = TRUE),
    all_three = sum(has_expt_ga_bal, na.rm = TRUE)
  ) %>%
  pivot_longer(everything(), names_to = "combination", values_to = "count") %>%
  mutate(percentage = round(count/sum(count)*100, 1))

# Table 3: 전체 진단 결과
table3_overall <- pat_nipaphp_integrated %>%
  summarise(
    total_patients = n(),
    direct_pos = sum(pos_direct, na.rm = TRUE),
    direct_neg = sum(neg_direct, na.rm = TRUE),
    culture_pos = sum(pos_cult, na.rm = TRUE),
    culture_neg = sum(neg_cult, na.rm = TRUE),
    overall_pos = sum(pos_all, na.rm = TRUE),
    overall_neg = sum(neg_all, na.rm = TRUE)
  ) %>%
  mutate(
    direct_pos_pct = round(direct_pos/total_patients*100, 1),
    direct_neg_pct = round(direct_neg/total_patients*100, 1),
    culture_pos_pct = round(culture_pos/total_patients*100, 1),
    culture_neg_pct = round(culture_neg/total_patients*100, 1),
    overall_pos_pct = round(overall_pos/total_patients*100, 1),
    overall_neg_pct = round(overall_neg/total_patients*100, 1)
  )

# Table 4: 검체별 진단 결과
create_specimen_results <- function(data, specimen_type) {
  has_col <- paste0("has_", tolower(specimen_type))
  posall_col <- paste0(tolower(specimen_type), "_posall")
  direct_col <- paste0(tolower(specimen_type), "_direct")
  culture_col <- paste0(tolower(specimen_type), "_culture")
  
  # has_col이 존재하는지 확인
  if(!has_col %in% colnames(data)) {
    return(data.frame(
      specimen = specimen_type,
      total_n = 0,
      combined_pos = 0, combined_pos_pct = 0,
      direct_pos = 0, direct_pos_pct = 0,
      culture_pos = 0, culture_pos_pct = 0
    ))
  }
  
  specimen_data <- data %>%
    filter(get(has_col) == TRUE)
  
  if(nrow(specimen_data) == 0) {
    return(data.frame(
      specimen = specimen_type,
      total_n = 0,
      combined_pos = 0, combined_pos_pct = 0,
      direct_pos = 0, direct_pos_pct = 0,
      culture_pos = 0, culture_pos_pct = 0
    ))
  }
  
  result <- data.frame(
    specimen = specimen_type,
    total_n = nrow(specimen_data),
    combined_pos = sum(specimen_data[[posall_col]] == "pos", na.rm = TRUE),
    direct_pos = sum(specimen_data[[direct_col]] == "pos", na.rm = TRUE),
    culture_pos = sum(specimen_data[[culture_col]] == "pos", na.rm = TRUE)
  ) %>%
    mutate(
      combined_pos_pct = round(combined_pos/total_n*100, 1),
      direct_pos_pct = round(direct_pos/total_n*100, 1),
      culture_pos_pct = round(culture_pos/total_n*100, 1)
    )
  
  return(result)
}

table4_results <- bind_rows(
  create_specimen_results(pat_nipaphp_integrated, "EXPT"),
  create_specimen_results(pat_nipaphp_integrated, "GA"),
  create_specimen_results(pat_nipaphp_integrated, "BAL")
)

# Table 5: 검체 조합별 성과
table5_combinations <- pat_nipaphp_integrated %>%
  mutate(
    specimen_group = case_when(
      has_expt_ga_bal ~ "All three",
      has_expt_ga & !has_bal ~ "EXPT + GA",
      has_expt_bal & !has_ga ~ "EXPT + BAL",
      has_ga_bal & !has_expt ~ "GA + BAL",
      has_expt & !has_ga & !has_bal ~ "EXPT only",
      has_ga & !has_expt & !has_bal ~ "GA only",
      has_bal & !has_expt & !has_ga ~ "BAL only",
      TRUE ~ "Others"
    )
  ) %>%
  group_by(specimen_group) %>%
  summarise(
    n_patients = n(),
    positive_n = sum(pos_all, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    positive_rate = round(positive_n/n_patients*100, 1),
    group_pct = round(n_patients/sum(n_patients)*100, 1)
  ) %>%
  arrange(desc(positive_rate))

# Table 6: 연령/성별별 결과
table6_demographics <- pat_nipaphp_integrated %>%
  mutate(
    age_group = case_when(
      age < 18 ~ "< 18",
      age >= 18 & age < 65 ~ "18-64",
      age >= 65 ~ "≥ 65",
      TRUE ~ "Unknown"
    )
  ) %>%
  group_by(age_group, sex) %>%
  summarise(
    n_patients = n(),
    positive_n = sum(pos_all, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    positive_rate = round(positive_n/n_patients*100, 1)
  ) %>%
  arrange(age_group, sex)

cat("테이블 생성 완료!\n")

# =============================================================================
# 2. 스타일 정의
# =============================================================================
# 헤더 스타일 (진한 파란색)
header_style <- createStyle(
  fontName = "Arial",
  fontSize = 12,
  fontColour = "white",
  halign = "center",
  valign = "center",
  textDecoration = "bold",
  fgFill = "#2F5597",
  border = "TopBottomLeftRight",
  borderColour = "white",
  borderStyle = "thin"
)

# 서브헤더 스타일 (중간 파란색)
subheader_style <- createStyle(
  fontName = "Arial",
  fontSize = 11,
  fontColour = "white",
  halign = "center",
  valign = "center",
  textDecoration = "bold",
  fgFill = "#5B9BD5",
  border = "TopBottomLeftRight",
  borderColour = "white",
  borderStyle = "thin"
)

# 일반 데이터 스타일
data_style <- createStyle(
  fontName = "Arial",
  fontSize = 10,
  halign = "center",
  valign = "center",
  border = "TopBottomLeftRight",
  borderColour = "#D9D9D9",
  borderStyle = "thin"
)

# 강조 스타일 (양성 결과용 - 노란색)
highlight_style <- createStyle(
  fontName = "Arial",
  fontSize = 10,
  halign = "center",
  valign = "center",
  textDecoration = "bold",
  fgFill = "#FFEB9C",
  border = "TopBottomLeftRight",
  borderColour = "#D9D9D9",
  borderStyle = "thin"
)

# 제목 스타일
title_style <- createStyle(
  fontName = "Arial",
  fontSize = 14,
  textDecoration = "bold",
  halign = "center",
  fgFill = "#E7E6E6",
  border = "TopBottomLeftRight",
  borderColour = "#D9D9D9",
  borderStyle = "thin"
)

# =============================================================================
# 3. Excel file
# =============================================================================
cat("Excel 파일 생성 중...\n")
wb <- createWorkbook()

# =============================================================================
# Table 1: 환자 기본 특성
# =============================================================================
addWorksheet(wb, "Table1_Patient_Characteristics")

# 제목
writeData(wb, "Table1_Patient_Characteristics", "Table 1. Patient Characteristics", startRow = 1)
mergeCells(wb, "Table1_Patient_Characteristics", cols = 1:2, rows = 1)
addStyle(wb, "Table1_Patient_Characteristics", title_style, rows = 1, cols = 1)

# 기본 특성 데이터 준비
basic_char_data <- data.frame(
  Characteristic = c(
    "Total patients, n",
    "Age, years (mean ± SD)",
    "Age, years (median, IQR)",
    "Age range (min-max)",
    "Male, n (%)",
    "Female, n (%)"
  ),
  Value = c(
    table1_basic$total_patients,
    paste0(table1_basic$age_mean, " ± ", table1_basic$age_sd),
    paste0(table1_basic$age_median, " (", table1_basic$age_q1, "-", table1_basic$age_q3, ")"),
    paste0(table1_basic$age_min, "-", table1_basic$age_max),
    paste0(table1_basic$male_n, " (", table1_basic$male_pct, "%)"),
    paste0(table1_basic$female_n, " (", table1_basic$female_pct, "%)")
  )
)

writeData(wb, "Table1_Patient_Characteristics", basic_char_data, startRow = 3)
addStyle(wb, "Table1_Patient_Characteristics", header_style, rows = 3, cols = 1:2)
for(i in 4:9) {
  addStyle(wb, "Table1_Patient_Characteristics", data_style, rows = i, cols = 1:2)
}

# 나이 그룹 테이블
writeData(wb, "Table1_Patient_Characteristics", "Age Groups Distribution", startRow = 11)
mergeCells(wb, "Table1_Patient_Characteristics", cols = 1:3, rows = 11)
addStyle(wb, "Table1_Patient_Characteristics", title_style, rows = 11, cols = 1)

age_groups_data <- table1_age_groups %>%
  select(age_group, n, percentage) %>%
  rename("Age Group" = age_group, "N" = n, "Percentage (%)" = percentage)

writeData(wb, "Table1_Patient_Characteristics", age_groups_data, startRow = 12)
addStyle(wb, "Table1_Patient_Characteristics", header_style, rows = 12, cols = 1:3)
for(i in 13:(12+nrow(age_groups_data))) {
  addStyle(wb, "Table1_Patient_Characteristics", data_style, rows = i, cols = 1:3)
}

setColWidths(wb, "Table1_Patient_Characteristics", cols = 1:3, widths = c(25, 15, 15))

#=====================================================
# Table 1: modified demographic1
#===============================================

#=============================================================================
# Demographics - 전체 재작성
# 기준: pat_nipaphp_integrated
# 검체 그룹: EXPT only / GA only / BAL only / 복합 / Others
# has_others = BA + Others 포함 플래그
#=============================================================================

library(openxlsx)
library(dplyr)
library(tidyr)
library(lubridate)

# ── 0. 공통 설정 ──────────────────────────────────────────────────────────────
AGE_BREAKS <- c(0, 17, 64, Inf)
AGE_LABELS <- c("< 18", "18-64", "≥ 65")

fmt_p <- function(p) {
  if (is.na(p))   return("N/A")
  if (p < 0.001)  return("<0.001")
  formatC(p, digits = 3, format = "f")
}

pct_str <- function(n, total) {
  paste0(n, " (", round(n / total * 100, 1), "%)")
}

# ── 1. 검체 그룹 분류 ─────────────────────────────────────────────────────────
# strictly only: 해당 검체만 있고 나머지는 전혀 없는 경우
pat_grouped <- pat_nipaphp_integrated %>%
  mutate(
    date_prelevement_parsed = dmy(date_prelevement),
    year = year(date_prelevement_parsed),
    age_group = cut(age,
                    breaks         = AGE_BREAKS,
                    labels         = AGE_LABELS,
                    right          = TRUE,
                    include.lowest = TRUE),
    sample_group = case_when(
      # strictly only: 해당 검체 외 모두 FALSE
      has_expt & !has_ga & !has_bal & !has_others ~ "EXPT only",
      has_ga   & !has_expt & !has_bal & !has_others ~ "GA only",
      has_bal  & !has_expt & !has_ga  & !has_others ~ "BAL only",
      # 복합 (others 없이 순수 조합)
      has_expt &  has_ga  & !has_bal & !has_others ~ "EXPT + GA",
      has_expt &  has_bal & !has_ga  & !has_others ~ "EXPT + BAL",
      has_ga   &  has_bal & !has_expt & !has_others ~ "GA + BAL",
      has_expt &  has_ga  &  has_bal & !has_others ~ "All three",
      # has_others가 포함된 모든 경우
      TRUE ~ "Others (incl. BA)"
    )
  )

# 분류 결과 확인
cat("=== 검체 그룹 분류 결과 ===\n")
pat_grouped %>%
  count(sample_group) %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  print()

# ── 2. 요약 함수 ──────────────────────────────────────────────────────────────
summarise_demo <- function(df) {
  n      <- nrow(df)
  age_v  <- df$age[!is.na(df$age)]
  male_n <- sum(df$sex == "M", na.rm = TRUE)
  fem_n  <- sum(df$sex == "F", na.rm = TRUE)
  
  ag <- df %>%
    count(age_group, .drop = FALSE) %>%
    mutate(cell = pct_str(n, !!n))
  
  ag_cells <- setNames(
    sapply(AGE_LABELS, function(lbl) {
      v <- ag$cell[as.character(ag$age_group) == lbl]
      if (length(v) == 0 || is.na(v)) "0 (0.0%)" else v
    }),
    AGE_LABELS
  )
  
  list(
    n           = as.character(n),
    age_mean_sd = paste0(round(mean(age_v), 1), " ± ", round(sd(age_v), 1)),
    male        = pct_str(male_n, n),
    female      = pct_str(fem_n,  n),
    ag_cells    = ag_cells,
    # raw (p-value용)
    age_raw     = age_v,
    sex_raw     = df$sex,
    age_grp_raw = df$age_group
  )
}

# ── 3. 전체 + BAL only / GA only 요약 (Table 1용) ────────────────────────────
pat_bal_ga <- pat_grouped %>%
  filter(sample_group %in% c("BAL only", "GA only")) %>%
  mutate(sample_group = factor(sample_group, levels = c("BAL only", "GA only")))

s_total <- summarise_demo(pat_bal_ga)
s_bal   <- summarise_demo(pat_bal_ga %>% filter(sample_group == "BAL only"))
s_ga    <- summarise_demo(pat_bal_ga %>% filter(sample_group == "GA only"))

n_total <- nrow(pat_bal_ga)
n_bal   <- sum(pat_bal_ga$sample_group == "BAL only")
n_ga    <- sum(pat_bal_ga$sample_group == "GA only")

cat("\n포함 환자 수 (BAL only vs GA only)\n")
cat("Total:", n_total, "| BAL only:", n_bal, "| GA only:", n_ga, "\n")

# ── 4. p-value (BAL only vs GA only) ─────────────────────────────────────────
# Age: t-test
p_age <- tryCatch(
  fmt_p(t.test(age ~ sample_group, data = pat_bal_ga)$p.value),
  error = function(e)
    fmt_p(wilcox.test(age ~ sample_group, data = pat_bal_ga)$p.value)
)

# Sex: Chi-square (전체) + Fisher (개별)
p_sex <- tryCatch(
  fmt_p(chisq.test(table(pat_bal_ga$sex,
                         pat_bal_ga$sample_group))$p.value),
  error = function(e) "N/A"
)
fisher_sex <- function(val) {
  tbl <- table(pat_bal_ga$sex == val, pat_bal_ga$sample_group)
  tryCatch(fmt_p(fisher.test(tbl)$p.value), error = function(e) "N/A")
}
p_male   <- fisher_sex("M")
p_female <- fisher_sex("F")

# Age group: Chi-square (전체) + Fisher (개별)
p_ag_overall <- tryCatch(
  fmt_p(chisq.test(table(pat_bal_ga$age_group,
                         pat_bal_ga$sample_group))$p.value),
  error = function(e) "N/A"
)
fisher_ag <- function(lbl) {
  tbl <- table(pat_bal_ga$age_group == lbl, pat_bal_ga$sample_group)
  tryCatch(fmt_p(fisher.test(tbl)$p.value), error = function(e) "N/A")
}
p_ag_each <- setNames(sapply(AGE_LABELS, fisher_ag), AGE_LABELS)

# ── 5. 데이터프레임 조립 ──────────────────────────────────────────────────────
col_names <- c(
  "Characteristic",
  paste0("Total (n=", n_total, ")"),
  paste0("BAL only (n=", n_bal, ")"),
  paste0("GA only (n=", n_ga, ")"),
  "p-value"
)

make_row <- function(label, total, bal, ga, p_val = "", indent = FALSE) {
  data.frame(
    Characteristic = if (indent) paste0("  ", label) else label,
    Total          = as.character(total),
    BAL_only       = as.character(bal),
    GA_only        = as.character(ga),
    p_value        = p_val,
    stringsAsFactors = FALSE,
    check.names    = FALSE
  )
}

basic_rows <- bind_rows(
  make_row("Total patients, n",
           s_total$n,           s_bal$n,           s_ga$n),
  make_row("Age, mean ± SD",
           s_total$age_mean_sd, s_bal$age_mean_sd, s_ga$age_mean_sd,
           p_val = p_age),
  make_row("Sex", "", "", "", p_val = p_sex),
  make_row("Male, n (%)",
           s_total$male, s_bal$male, s_ga$male,
           p_val = p_male, indent = TRUE),
  make_row("Female, n (%)",
           s_total$female, s_bal$female, s_ga$female,
           p_val = p_female, indent = TRUE)
)
colnames(basic_rows) <- col_names

age_group_rows <- bind_rows(
  lapply(seq_along(AGE_LABELS), function(i) {
    lbl <- AGE_LABELS[i]
    make_row(lbl,
             s_total$ag_cells[lbl],
             s_bal$ag_cells[lbl],
             s_ga$ag_cells[lbl],
             p_val  = p_ag_each[lbl],
             indent = TRUE)
  })
)
colnames(age_group_rows) <- col_names

# ── 6. 검체 조합 분포 테이블 (전체 환자 기준) ────────────────────────────────
group_order <- c("EXPT only","GA only","BAL only",
                 "EXPT + GA","EXPT + BAL","GA + BAL",
                 "All three","Others (incl. BA)")

sample_dist <- pat_grouped %>%
  count(sample_group) %>%
  mutate(
    sample_group = factor(sample_group, levels = group_order),
    pct          = round(n / sum(n) * 100, 1),
    cell         = paste0(n, " (", pct, "%)")
  ) %>%
  arrange(sample_group) %>%
  select("Sample Group" = sample_group,
         "n (%)"        = cell)

# ── 7. Excel 출력 ─────────────────────────────────────────────────────────────
wb <- createWorkbook()

# 스타일
sty <- list(
  title = createStyle(
    fontSize = 12, fontColour = "#FFFFFF", fgFill = "#1F3864",
    textDecoration = "bold", halign = "LEFT", wrapText = TRUE
  ),
  section = createStyle(
    fontSize = 10, fontColour = "#FFFFFF", fgFill = "#2F5496",
    textDecoration = "bold", halign = "LEFT",
    border = "TopBottomLeftRight", borderColour = "#FFFFFF"
  ),
  header = createStyle(
    fontSize = 10, fontColour = "#FFFFFF", fgFill = "#4472C4",
    textDecoration = "bold", halign = "CENTER", wrapText = TRUE,
    border = "TopBottomLeftRight", borderColour = "#FFFFFF"
  ),
  label = createStyle(
    fontSize = 10, halign = "LEFT",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  data = createStyle(
    fontSize = 10, halign = "CENTER",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  pval = createStyle(
    fontSize = 10, halign = "CENTER", textDecoration = "italic",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  note = createStyle(
    fontSize = 9, textDecoration = "italic", wrapText = TRUE
  )
)

# ── 헬퍼: 섹션+테이블 쓰기 함수 ──────────────────────────────────────────────
write_section <- function(wb, ws, title_txt, df, start_row, sty, n_cols) {
  # 섹션 헤더
  writeData(wb, ws, title_txt, startRow = start_row)
  mergeCells(wb, ws, cols = 1:n_cols, rows = start_row)
  addStyle(wb, ws, sty$section, rows = start_row, cols = 1)
  
  # 컬럼 헤더
  hdr_row <- start_row + 1
  writeData(wb, ws, df, startRow = hdr_row, colNames = TRUE, rowNames = FALSE)
  addStyle(wb, ws, sty$header, rows = hdr_row, cols = 1:n_cols)
  setRowHeights(wb, ws, rows = hdr_row, heights = 28)
  
  # 데이터 행
  n_data <- nrow(df)
  for (r in (hdr_row + 1):(hdr_row + n_data)) {
    addStyle(wb, ws, sty$label, rows = r, cols = 1)
    addStyle(wb, ws, sty$data,  rows = r, cols = 2:(n_cols - 1))
    addStyle(wb, ws, sty$pval,  rows = r, cols = n_cols)
  }
  
  # 다음 섹션 시작 행 반환
  return(hdr_row + n_data + 1)
}

# ── Sheet 1: Table 1 (BAL only vs GA only) ────────────────────────────────────
ws1    <- "Table1_BAL_vs_GA"
addWorksheet(wb, ws1)
n_cols <- length(col_names)   # 5

# 제목
writeData(wb, ws1,
          "Table 1. Patient Characteristics: BAL only vs GA only",
          startRow = 1)
mergeCells(wb, ws1, cols = 1:n_cols, rows = 1)
addStyle(wb, ws1, sty$title, rows = 1, cols = 1)
setRowHeights(wb, ws1, rows = 1, heights = 22)

next_row <- write_section(wb, ws1, "Basic Characteristics",
                          basic_rows,     start_row = 2, sty, n_cols)
next_row <- write_section(wb, ws1, "Age Group Distribution",
                          age_group_rows, start_row = next_row, sty, n_cols)

# 각주
footnote <- paste0(
  "Abbreviations: BAL, bronchoalveolar lavage; GA, gastric aspirate.\n",
  "Only patients receiving exclusively BAL or GA specimens are included.\n",
  "Patients with mixed specimen types (EXPT, BA, Others) are excluded.\n",
  "p-values: Age — independent samples t-test; ",
  "Sex / Age group — Chi-square (overall) and Fisher's exact test (per category)."
)
writeData(wb, ws1, footnote, startRow = next_row + 1)
mergeCells(wb, ws1, cols = 1:n_cols,
           rows = (next_row + 1):(next_row + 4))
addStyle(wb, ws1, sty$note, rows = next_row + 1, cols = 1)
setRowHeights(wb, ws1, rows = next_row + 1, heights = 65)

setColWidths(wb, ws1, cols = 1:n_cols, widths = c(24, 16, 16, 16, 12))

# ── Sheet 2: 검체 조합 분포 ───────────────────────────────────────────────────
ws2 <- "Sample_Distribution"
addWorksheet(wb, ws2)

writeData(wb, ws2,
          "Sample Type Distribution (All Patients)",
          startRow = 1)
mergeCells(wb, ws2, cols = 1:2, rows = 1)
addStyle(wb, ws2, sty$title, rows = 1, cols = 1)

writeData(wb, ws2, sample_dist, startRow = 2,
          colNames = TRUE, rowNames = FALSE)
addStyle(wb, ws2, sty$header, rows = 2, cols = 1:2)
for (r in 3:(2 + nrow(sample_dist))) {
  addStyle(wb, ws2, sty$label, rows = r, cols = 1)
  addStyle(wb, ws2, sty$data,  rows = r, cols = 2)
}
setColWidths(wb, ws2, cols = 1:2, widths = c(24, 16))

# ── 저장 ──────────────────────────────────────────────────────────────────────
saveWorkbook(wb, "output/Table1_demo.xlsx", overwrite = TRUE)
cat("\n✓ 저장 완료 → output/Table1_demo.xlsx\n")



#=====================================================
# Table 2: modified demographic2
#===============================================
#=============================================================================
# Table 2: 환자 기본 특성 (BAL only vs GA only)
# - 둘 다 받은 환자(Both) 및 Others 제외
# - 통계량: Age mean±SD, Sex, Age group (<18 / 18-64 / ≥65)
# - p-value: Age → t-test, Sex / Age group → Chi-square
#=============================================================================

library(openxlsx)
library(dplyr)

# ── 0. 공통 설정 ──────────────────────────────────────────────────────────────
AGE_BREAKS <- c(0, 17, 64, Inf)
AGE_LABELS <- c("<18", "18-64", "≥65")

fmt_p <- function(p) {
  if (is.na(p))    return("N/A")
  if (p < 0.001)   return("<0.001")
  formatC(p, digits = 3, format = "f")
}

# ── 1. 그룹 분류 및 필터링 ───────────────────────────────────────────────────
pat_grouped <- pat_nipaphp_integrated %>%
  mutate(
    sample_group = case_when(
      has_bal & !has_ga & !has_expt & !has_others ~ "BAL only",
      has_ga & !has_bal & !has_expt & !has_others ~ "GA only",
      TRUE               ~ "Exclude"
    )
  ) %>%
  filter(sample_group != "Exclude") %>%
  mutate(sample_group = factor(sample_group, levels = c("BAL only", "GA only")))

n_bal   <- sum(pat_grouped$sample_group == "BAL only")
n_ga    <- sum(pat_grouped$sample_group == "GA only")
n_total <- nrow(pat_grouped)

cat("포함 환자 수 — Total:", n_total,
    "| BAL only:", n_bal,
    "| GA only:",  n_ga, "\n")

# ── 2. 그룹별 요약 함수 ──────────────────────────────────────────────────────
summarise_group <- function(df) {
  n <- nrow(df)
  
  # Age
  age_vals <- df$age[!is.na(df$age)]
  age_mean_sd <- paste0(round(mean(age_vals), 1), " ± ", round(sd(age_vals), 1))
  
  # Sex  ※ 실제 코드값이 다르면 "M"/"F" 부분을 수정하세요
  male_n   <- sum(df$sex == "M", na.rm = TRUE)
  female_n <- sum(df$sex == "F", na.rm = TRUE)
  male_str   <- paste0(male_n,   " (", round(male_n   / n * 100, 1), "%)")
  female_str <- paste0(female_n, " (", round(female_n / n * 100, 1), "%)")
  
  # Age group
  ag <- df %>%
    mutate(age_group = cut(age,
                           breaks         = AGE_BREAKS,
                           labels         = AGE_LABELS,
                           right          = TRUE,
                           include.lowest = TRUE)) %>%
    count(age_group, .drop = FALSE) %>%
    mutate(pct = round(n / !!n * 100, 1),
           cell = paste0(n, " (", pct, "%)"))
  
  # AGE_LABELS 순서대로 cell 값 추출
  ag_cells <- setNames(
    sapply(AGE_LABELS, function(lbl) {
      val <- ag$cell[as.character(ag$age_group) == lbl]
      if (length(val) == 0 || is.na(val)) "0 (0.0%)" else val
    }),
    AGE_LABELS
  )
  
  list(
    n           = as.character(n),
    age_mean_sd = age_mean_sd,
    male        = male_str,
    female      = female_str,
    ag_cells    = ag_cells
  )
}

s_all <- summarise_group(pat_grouped)
s_bal <- summarise_group(pat_grouped %>% filter(sample_group == "BAL only"))
s_ga  <- summarise_group(pat_grouped %>% filter(sample_group == "GA only"))

# ── 3. p-value ────────────────────────────────────────────────────────────────
# Age: t-test
p_age <- tryCatch(
  fmt_p(t.test(age ~ sample_group, data = pat_grouped)$p.value),
  error = function(e) fmt_p(wilcox.test(age ~ sample_group, data = pat_grouped)$p.value)
)

# Sex 전체: Chi-square
p_sex <- tryCatch(
  fmt_p(chisq.test(table(pat_grouped$sex, pat_grouped$sample_group))$p.value),
  error = function(e) "N/A"
)

# Sex 각 항목별 (Male / Female): Fisher's exact test
fisher_sex <- function(sex_val) {
  tbl <- table(pat_grouped$sex == sex_val, pat_grouped$sample_group)
  tryCatch(fmt_p(fisher.test(tbl)$p.value), error = function(e) "N/A")
}
p_male   <- fisher_sex("M")
p_female <- fisher_sex("F")

# Age group: age_group 컬럼 추가
pat_ag <- pat_grouped %>%
  mutate(age_group = cut(age,
                         breaks         = AGE_BREAKS,
                         labels         = AGE_LABELS,
                         right          = TRUE,
                         include.lowest = TRUE))

# Age group 전체: Chi-square
p_ag_overall <- tryCatch(
  fmt_p(chisq.test(table(pat_ag$age_group, pat_ag$sample_group))$p.value),
  error = function(e) "N/A"
)

# Age group 각 구간별: Fisher's exact test (해당 구간 vs 나머지)
fisher_ag <- function(lbl) {
  tbl <- table(pat_ag$age_group == lbl, pat_ag$sample_group)
  tryCatch(fmt_p(fisher.test(tbl)$p.value), error = function(e) "N/A")
}
p_ag_each <- setNames(sapply(AGE_LABELS, fisher_ag), AGE_LABELS)

# ── 4. 데이터프레임 조립 ──────────────────────────────────────────────────────
col_names <- c(
  "Characteristic",
  paste0("Total (n=", n_total, ")"),
  paste0("BAL only (n=", n_bal, ")"),
  paste0("GA only (n=", n_ga, ")"),
  "p-value"
)

make_row <- function(label, total, bal, ga, p_val = "", indent = FALSE) {
  data.frame(
    Characteristic = if (indent) paste0("  ", label) else label,
    Total          = as.character(total),
    BAL_only       = as.character(bal),
    GA_only        = as.character(ga),
    p_value        = p_val,
    stringsAsFactors = FALSE,
    check.names    = FALSE
  )
}

# 기본특성
basic_rows <- bind_rows(
  make_row("Total patients, n",
           s_all$n,           s_bal$n,           s_ga$n),
  make_row("Age, mean ± SD",
           s_all$age_mean_sd, s_bal$age_mean_sd, s_ga$age_mean_sd,
           p_val = p_age),
  make_row("Sex", "", "", "",
           p_val = p_sex),                          # Sex 행: 전체 p-value
  make_row("Male, n (%)",
           s_all$male,   s_bal$male,   s_ga$male,
           p_val = p_male,   indent = TRUE),         # Male 개별 p-value
  make_row("Female, n (%)",
           s_all$female, s_bal$female, s_ga$female,
           p_val = p_female, indent = TRUE)          # Female 개별 p-value
)
colnames(basic_rows) <- col_names

# 연령대 (전체 p-value는 첫 번째 구간 행, 각 구간별 p-value는 해당 행)
age_group_rows <- bind_rows(
  lapply(seq_along(AGE_LABELS), function(i) {
    lbl <- AGE_LABELS[i]
    make_row(lbl,
             s_all$ag_cells[lbl],
             s_bal$ag_cells[lbl],
             s_ga$ag_cells[lbl],
             p_val  = p_ag_each[lbl],   # 각 구간별 Fisher p-value
             indent = TRUE)
  })
)
colnames(age_group_rows) <- col_names

# ── 4. 데이터프레임 조립 ──────────────────────────────────────────────────────
col_names <- c(
  "Characteristic",
  paste0("Total (n=", n_total, ")"),
  paste0("BAL only (n=", n_bal, ")"),
  paste0("GA only (n=", n_ga, ")"),
  "p-value"
)

make_row <- function(label, total, bal, ga, p_val = "", indent = FALSE) {
  data.frame(
    Characteristic = if (indent) paste0("  ", label) else label,
    Total          = as.character(total),
    BAL_only       = as.character(bal),
    GA_only        = as.character(ga),
    p_value        = p_val,
    stringsAsFactors = FALSE,
    check.names    = FALSE
  )
}

# 기본특성
basic_rows <- bind_rows(
  make_row("Total patients, n",
           s_all$n,           s_bal$n,           s_ga$n),
  make_row("Age, mean ± SD",
           s_all$age_mean_sd, s_bal$age_mean_sd, s_ga$age_mean_sd, p_val = p_age),
  make_row("Sex", "", "", "", p_val = p_sex),
  make_row("Male, n (%)",
           s_all$male,   s_bal$male,   s_ga$male,   indent = TRUE),
  make_row("Female, n (%)",
           s_all$female, s_bal$female, s_ga$female, indent = TRUE)
)
colnames(basic_rows) <- col_names

# 연령대
age_group_rows <- bind_rows(
  lapply(seq_along(AGE_LABELS), function(i) {
    lbl <- AGE_LABELS[i]
    make_row(lbl,
             s_all$ag_cells[lbl],
             s_bal$ag_cells[lbl],
             s_ga$ag_cells[lbl],
             p_val  = if (i == 1) p_ag else "",
             indent = TRUE)
  })
)
colnames(age_group_rows) <- col_names

# ── 5. Excel 출력 ─────────────────────────────────────────────────────────────
if (!exists("wb")) wb <- createWorkbook()

ws <- "Table1_BAL_vs_GA"
if (ws %in% names(wb)) removeWorksheet(wb, ws)
addWorksheet(wb, ws)

# 스타일
title_sty <- createStyle(
  fontSize = 12, fontColour = "#FFFFFF", fgFill = "#1F3864",
  textDecoration = "bold", halign = "LEFT", wrapText = TRUE
)
section_sty <- createStyle(
  fontSize = 10, fontColour = "#FFFFFF", fgFill = "#2F5496",
  textDecoration = "bold", halign = "LEFT",
  border = "TopBottomLeftRight", borderColour = "#FFFFFF"
)
header_sty <- createStyle(
  fontSize = 10, fontColour = "#FFFFFF", fgFill = "#4472C4",
  textDecoration = "bold", halign = "CENTER", wrapText = TRUE,
  border = "TopBottomLeftRight", borderColour = "#FFFFFF"
)
label_sty <- createStyle(
  fontSize = 10, halign = "LEFT",
  border = "TopBottomLeftRight", borderColour = "#D9D9D9"
)
data_sty <- createStyle(
  fontSize = 10, halign = "CENTER",
  border = "TopBottomLeftRight", borderColour = "#D9D9D9"
)
pval_sty <- createStyle(
  fontSize = 10, halign = "CENTER", textDecoration = "italic",
  border = "TopBottomLeftRight", borderColour = "#D9D9D9"
)
note_sty <- createStyle(fontSize = 9, textDecoration = "italic", wrapText = TRUE)

n_cols <- length(col_names)  # 5

# 행 위치
r_title    <- 1
r_bc_hdr   <- 2
r_bc_col   <- 3
r_bc_data  <- 4
n_basic    <- nrow(basic_rows)
r_ag_hdr   <- r_bc_data + n_basic
r_ag_col   <- r_ag_hdr  + 1
r_ag_data  <- r_ag_col  + 1
n_ag       <- nrow(age_group_rows)
r_note     <- r_ag_data + n_ag + 1

# 제목
writeData(wb, ws,
          "Table 1. Patient Characteristics: BAL only vs GA only",
          startRow = r_title)
mergeCells(wb, ws, cols = 1:n_cols, rows = r_title)
addStyle(wb, ws, title_sty, rows = r_title, cols = 1)
setRowHeights(wb, ws, rows = r_title, heights = 22)

# Basic Characteristics 섹션
writeData(wb, ws, "Basic Characteristics", startRow = r_bc_hdr)
mergeCells(wb, ws, cols = 1:n_cols, rows = r_bc_hdr)
addStyle(wb, ws, section_sty, rows = r_bc_hdr, cols = 1)

writeData(wb, ws, basic_rows, startRow = r_bc_col, colNames = TRUE, rowNames = FALSE)
addStyle(wb, ws, header_sty, rows = r_bc_col, cols = 1:n_cols)
setRowHeights(wb, ws, rows = r_bc_col, heights = 30)

for (r in r_bc_data:(r_bc_data + n_basic - 1)) {
  addStyle(wb, ws, label_sty, rows = r, cols = 1)
  addStyle(wb, ws, data_sty,  rows = r, cols = 2:(n_cols - 1))
  addStyle(wb, ws, pval_sty,  rows = r, cols = n_cols)
}

# Age Group 섹션
writeData(wb, ws, "Age Group Distribution", startRow = r_ag_hdr)
mergeCells(wb, ws, cols = 1:n_cols, rows = r_ag_hdr)
addStyle(wb, ws, section_sty, rows = r_ag_hdr, cols = 1)

writeData(wb, ws, age_group_rows, startRow = r_ag_col, colNames = TRUE, rowNames = FALSE)
addStyle(wb, ws, header_sty, rows = r_ag_col, cols = 1:n_cols)
setRowHeights(wb, ws, rows = r_ag_col, heights = 30)

for (r in r_ag_data:(r_ag_data + n_ag - 1)) {
  addStyle(wb, ws, label_sty, rows = r, cols = 1)
  addStyle(wb, ws, data_sty,  rows = r, cols = 2:(n_cols - 1))
  addStyle(wb, ws, pval_sty,  rows = r, cols = n_cols)
}

# 각주
footnote <- paste0(
  "Abbreviations: BAL, bronchoalveolar lavage; GA, gastric aspirate.\n",
  "Patients who received both BAL and GA, or other sample types, were excluded.\n",
  "p-values: Age — independent samples t-test; Sex, Age group — Chi-square test."
)
writeData(wb, ws, footnote, startRow = r_note)
mergeCells(wb, ws, cols = 1:n_cols, rows = r_note:(r_note + 2))
addStyle(wb, ws, note_sty, rows = r_note, cols = 1)
setRowHeights(wb, ws, rows = r_note, heights = 55)

# 열 너비
setColWidths(wb, ws,
             cols   = 1:n_cols,
             widths = c(24, 16, 16, 16, 12))

# 저장
saveWorkbook(wb, "output/Table1_demoBAL_vs_GA.xlsx", overwrite = TRUE)
cat("✓ 저장 완료 → output/Table1_demoBAL_vs_GA.xlsx\n")
# =============================================================================
# Table 2: 검체 유형 분포
# =============================================================================
addWorksheet(wb, "Table2_Specimen_Distribution")

writeData(wb, "Table2_Specimen_Distribution", "Table 2. Distribution of Specimen Types", startRow = 1)
mergeCells(wb, "Table2_Specimen_Distribution", cols = 1:3, rows = 1)
addStyle(wb, "Table2_Specimen_Distribution", title_style, rows = 1, cols = 1)

# 검체 분포 데이터
specimen_dist_data <- data.frame(
  `Specimen Type` = c("Expectoration (EXPT)", "Gastric Aspirate (GA)", 
                      "Bronchoalveolar Lavage (BAL)", "Others"),
  `N` = c(table2_specimens$expt_n, table2_specimens$ga_n, 
          table2_specimens$bal_n, table2_specimens$others_n),
  `Percentage` = c(table2_specimens$expt_pct, table2_specimens$ga_pct,
                   table2_specimens$bal_pct, table2_specimens$others_pct)
)

writeData(wb, "Table2_Specimen_Distribution", specimen_dist_data, startRow = 3)
addStyle(wb, "Table2_Specimen_Distribution", header_style, rows = 3, cols = 1:3)
for(i in 4:7) {
  addStyle(wb, "Table2_Specimen_Distribution", data_style, rows = i, cols = 1:3)
}

# 검체 조합 데이터
writeData(wb, "Table2_Specimen_Distribution", "Specimen Combinations", startRow = 9)
mergeCells(wb, "Table2_Specimen_Distribution", cols = 1:3, rows = 9)
addStyle(wb, "Table2_Specimen_Distribution", title_style, rows = 9, cols = 1)

combinations_data <- table2_combinations %>%
  mutate(
    combination_name = case_when(
      combination == "expt_only" ~ "EXPT only",
      combination == "ga_only" ~ "GA only",
      combination == "bal_only" ~ "BAL only",
      combination == "expt_ga" ~ "EXPT + GA",
      combination == "expt_bal" ~ "EXPT + BAL",
      combination == "ga_bal" ~ "GA + BAL",
      combination == "all_three" ~ "All three",
      TRUE ~ combination
    )
  ) %>%
  select(combination_name, count, percentage) %>%
  rename("Combination" = combination_name, "N" = count, "Percentage (%)" = percentage)

writeData(wb, "Table2_Specimen_Distribution", combinations_data, startRow = 10)
addStyle(wb, "Table2_Specimen_Distribution", header_style, rows = 10, cols = 1:3)
for(i in 11:(10+nrow(combinations_data))) {
  addStyle(wb, "Table2_Specimen_Distribution", data_style, rows = i, cols = 1:3)
}

setColWidths(wb, "Table2_Specimen_Distribution", cols = 1:3, widths = c(30, 10, 15))

# =============================================================================
# Table 3: 전체 진단 결과
# =============================================================================
addWorksheet(wb, "Table3_Overall_Results")

writeData(wb, "Table3_Overall_Results", "Table 3. Overall Diagnostic Results", startRow = 1)
mergeCells(wb, "Table3_Overall_Results", cols = 1:4, rows = 1)
addStyle(wb, "Table3_Overall_Results", title_style, rows = 1, cols = 1)

overall_results_data <- data.frame(
  `Test Type` = c("Direct Examination", "", "Culture", "", "Combined (Any Positive)", ""),
  `Result` = rep(c("Positive", "Negative"), 3),
  `N` = c(table3_overall$direct_pos, table3_overall$direct_neg,
          table3_overall$culture_pos, table3_overall$culture_neg,
          table3_overall$overall_pos, table3_overall$overall_neg),
  `Percentage` = c(table3_overall$direct_pos_pct, table3_overall$direct_neg_pct,
                   table3_overall$culture_pos_pct, table3_overall$culture_neg_pct,
                   table3_overall$overall_pos_pct, table3_overall$overall_neg_pct)
)

writeData(wb, "Table3_Overall_Results", overall_results_data, startRow = 3)
addStyle(wb, "Table3_Overall_Results", header_style, rows = 3, cols = 1:4)

# 양성 결과 강조
positive_rows <- c(4, 6, 8)
for(row in positive_rows) {
  addStyle(wb, "Table3_Overall_Results", highlight_style, rows = row, cols = 1:4)
}

# 음성 결과
negative_rows <- c(5, 7, 9)
for(row in negative_rows) {
  addStyle(wb, "Table3_Overall_Results", data_style, rows = row, cols = 1:4)
}

setColWidths(wb, "Table3_Overall_Results", cols = 1:4, widths = c(25, 15, 10, 15))

# =============================================================================
# Table 4: 검체별 진단 결과
# =============================================================================
addWorksheet(wb, "Table4_Results_by_Specimen")

writeData(wb, "Table4_Results_by_Specimen", "Table 4. Diagnostic Results by Specimen Type", startRow = 1)
mergeCells(wb, "Table4_Results_by_Specimen", cols = 1:5, rows = 1)
addStyle(wb, "Table4_Results_by_Specimen", title_style, rows = 1, cols = 1)

specimen_results_data <- table4_results %>%
  mutate(
    `Combined Positive` = paste0(combined_pos, " (", combined_pos_pct, "%)"),
    `Direct Positive` = paste0(direct_pos, " (", direct_pos_pct, "%)"),
    `Culture Positive` = paste0(culture_pos, " (", culture_pos_pct, "%)")
  ) %>%
  select(specimen, total_n, `Combined Positive`, `Direct Positive`, `Culture Positive`) %>%
  rename("Specimen Type" = specimen, "Total N" = total_n)

writeData(wb, "Table4_Results_by_Specimen", specimen_results_data, startRow = 3)
addStyle(wb, "Table4_Results_by_Specimen", header_style, rows = 3, cols = 1:5)

# 높은 양성률 강조
for(i in 1:nrow(specimen_results_data)) {
  row_num <- 3 + i
  if(table4_results$combined_pos_pct[i] > 15) {  # 15% 이상 강조
    addStyle(wb, "Table4_Results_by_Specimen", highlight_style, rows = row_num, cols = 1:5)
  } else {
    addStyle(wb, "Table4_Results_by_Specimen", data_style, rows = row_num, cols = 1:5)
  }
}

setColWidths(wb, "Table4_Results_by_Specimen", cols = 1:5, widths = c(20, 12, 18, 18, 18))

# =============================================================================
# Table 5: 검체 조합별 성과
# =============================================================================
addWorksheet(wb, "Table5_Combination_Performance")

writeData(wb, "Table5_Combination_Performance", "Table 5. Diagnostic Performance by Specimen Combinations", startRow = 1)
mergeCells(wb, "Table5_Combination_Performance", cols = 1:4, rows = 1)
addStyle(wb, "Table5_Combination_Performance", title_style, rows = 1, cols = 1)

performance_data <- table5_combinations %>%
  mutate(
    `Total N (%)` = paste0(n_patients, " (", group_pct, "%)"),
    `Positive N (%)` = paste0(positive_n, " (", positive_rate, "%)")
  ) %>%
  select(specimen_group, `Total N (%)`, `Positive N (%)`, positive_rate) %>%
  rename("Specimen Combination" = specimen_group, "Positive Rate (%)" = positive_rate)

writeData(wb, "Table5_Combination_Performance", performance_data, startRow = 3)
addStyle(wb, "Table5_Combination_Performance", header_style, rows = 3, cols = 1:4)

# 상위 3개 조합 강조
for(i in 1:min(3, nrow(performance_data))) {
  row_num <- 3 + i
  addStyle(wb, "Table5_Combination_Performance", highlight_style, rows = row_num, cols = 1:4)
}

# 나머지 일반 스타일
if(nrow(performance_data) > 3) {
  for(i in 4:nrow(performance_data)) {
    row_num <- 3 + i
    addStyle(wb, "Table5_Combination_Performance", data_style, rows = row_num, cols = 1:4)
  }
}

setColWidths(wb, "Table5_Combination_Performance", cols = 1:4, widths = c(25, 15, 15, 18))

# =============================================================================
# Table 6: 연령/성별별 결과
# =============================================================================
addWorksheet(wb, "Table6_Demographics")

writeData(wb, "Table6_Demographics", "Table 6. Diagnostic Results by Age Group and Sex", startRow = 1)
mergeCells(wb, "Table6_Demographics", cols = 1:4, rows = 1)
addStyle(wb, "Table6_Demographics", title_style, rows = 1, cols = 1)

demographics_data <- table6_demographics %>%
  mutate(
    `Age-Sex Group` = paste0(age_group, " years, ", ifelse(sex == "M", "Male", "Female")),
    `Positive N (%)` = paste0(positive_n, " (", positive_rate, "%)")
  ) %>%
  select(`Age-Sex Group`, n_patients, `Positive N (%)`, positive_rate) %>%
  rename("Total N" = n_patients, "Positive Rate (%)" = positive_rate)

writeData(wb, "Table6_Demographics", demographics_data, startRow = 3)
addStyle(wb, "Table6_Demographics", header_style, rows = 3, cols = 1:4)

# 평균보다 높은 양성률 강조
mean_positive_rate <- mean(demographics_data$`Positive Rate (%)`, na.rm = TRUE)
for(i in 1:nrow(demographics_data)) {
  row_num <- 3 + i
  if(demographics_data$`Positive Rate (%)`[i] > mean_positive_rate) {
    addStyle(wb, "Table6_Demographics", highlight_style, rows = row_num, cols = 1:4)
  } else {
    addStyle(wb, "Table6_Demographics", data_style, rows = row_num, cols = 1:4)
  }
}

setColWidths(wb, "Table6_Demographics", cols = 1:4, widths = c(25, 12, 15, 18))

# Excel 파일 저장
saveWorkbook(wb, "output/TB_Descriptive_Tables.xlsx", overwrite = TRUE)


##################################################################################
#new classification by Prof. Nathan 07/08/25
################################################################################
library(dplyr)
library(openxlsx)

# 분석용 데이터 준비 (모든 검사가 있는 환자들)
hierarchical_analysis <- pat_nipaphp_integrated %>%
  mutate(
    # Direct test 결과 정리 (pos, neg, sus, others)
    expt_direct_status = case_when(
      expt_direct == "pos" ~ "pos",
      expt_direct == "neg" ~ "neg", 
      expt_direct == "sus" ~ "sus",
      TRUE ~ "others"
    ),
    ga_direct_status = case_when(
      ga_direct == "pos" ~ "pos",
      ga_direct == "neg" ~ "neg",
      ga_direct == "sus" ~ "sus", 
      TRUE ~ "others"
    ),
    bal_direct_status = case_when(
      bal_direct == "pos" ~ "pos",
      bal_direct == "neg" ~ "neg",
      bal_direct == "sus" ~ "sus",
      TRUE ~ "others"
    ),
    
    # Culture test 결과 정리
    expt_culture_status = case_when(
      expt_culture == "pos" ~ "pos",
      expt_culture == "neg" ~ "neg",
      TRUE ~ "others"
    ),
    ga_culture_status = case_when(
      ga_culture == "pos" ~ "pos", 
      ga_culture == "neg" ~ "neg",
      TRUE ~ "others"
    ),
    bal_culture_status = case_when(
      bal_culture == "pos" ~ "pos",
      bal_culture == "neg" ~ "neg",
      TRUE ~ "others"
    ),
    
    # Any culture positive (gold standard for sensitivity calculation)
    any_culture_pos = (expt_culture_status == "pos" | 
                         ga_culture_status == "pos" | 
                         bal_culture_status == "pos")
  )

cat("=== 분석 대상 환자 현황 ===\n")
cat("총 환자 수:", nrow(hierarchical_analysis), "\n")
cat("Any culture positive:", sum(hierarchical_analysis$any_culture_pos), "\n\n")

# =============================================================================
# 계층적 진단 환자 수 계산
# =============================================================================

# 1. (expectoration direct = positive)
expt_direct_diagnosed <- hierarchical_analysis %>%
  filter(expt_direct_status == "pos") %>%
  nrow()

cat("1. (expectoration direct = positive):", expt_direct_diagnosed, "명\n")

# 2. (expectoration direct = neg or sus or not tested) + (gastric aspiration direct = pos)
ga_direct_diagnosed <- hierarchical_analysis %>%
  filter(
    expt_direct_status %in% c("neg", "sus", "others") &
      ga_direct_status == "pos"
  ) %>%
  nrow()

cat("2. (expectoration direct = neg or sus or not tested) + (gastric aspiration direct = pos):", ga_direct_diagnosed, "명\n")

# 3. (expectoration direct = neg or sus or not tested) + (gastric aspiration direct = neg or sus or not tested) + (BAL direct = pos)
bal_direct_diagnosed <- hierarchical_analysis %>%
  filter(
    expt_direct_status %in% c("neg", "sus", "others") &
      ga_direct_status %in% c("neg", "sus", "others") &
      bal_direct_status == "pos"
  ) %>%
  nrow()

cat("3. (expectoration direct = neg or sus or not tested) + (gastric aspiration direct = neg or sus or not tested) + (BAL direct = pos):", bal_direct_diagnosed, "명\n")

# 4.  (exp culture = pos)
expt_culture_diagnosed <- hierarchical_analysis %>%
  filter(
    expt_culture_status == "pos"
  ) %>%
  nrow()

cat("4. (exp culture = pos):", expt_culture_diagnosed, "명\n")

# 5.  (exp culture = neg or not tested) + (gastric aspiration culture = pos)
ga_culture_diagnosed <- hierarchical_analysis %>%
  filter(
    expt_culture_status %in% c("neg", "others") &
      ga_culture_status == "pos"
  ) %>%
  nrow()

cat("5.  (exp culture = neg or not tested) + (gastric aspiration culture = pos):", ga_culture_diagnosed, "명\n")

# 6. (exp culture = neg or not tested) + (gastric aspiration culture = neg or not tested) + (BAL culture = pos)
bal_culture_diagnosed <- hierarchical_analysis %>%
  filter(
    expt_culture_status %in% c("neg", "others") &
      ga_culture_status %in% c("neg", "others") &
      bal_culture_status == "pos"
  ) %>%
  nrow()

cat("6.  (exp culture = neg or not tested) + (gastric aspiration culture = neg or not tested) + (BAL culture = pos):", bal_culture_diagnosed, "명\n\n")

# =============================================================================
# Sensitivity 
# =============================================================================

# Total patients with any culture positive 
total_culture_positive <- sum(hierarchical_analysis$any_culture_pos)
cat("Any culture positive:", total_culture_positive, "patients\n\n")

# Direct test sensitivity 

# 1. Expectoration direct sensitivity
expt_direct_and_culture_pos <- hierarchical_analysis %>%
  filter(expt_direct_status == "pos" & any_culture_pos == TRUE) %>%
  nrow()

expt_direct_sensitivity <- expt_direct_and_culture_pos / total_culture_positive

cat("1. Expectoration Direct Sensitivity:\n")
cat("   - Expt direct+ AND any culture+:", expt_direct_and_culture_pos, "patients\n")
cat("   - Sensitivity:", round(expt_direct_sensitivity * 100, 2), "%\n\n")

# 2. GA direct sensitivity  
ga_direct_and_culture_pos <- hierarchical_analysis %>%
  filter(ga_direct_status == "pos" & any_culture_pos == TRUE) %>%
  nrow()

ga_direct_sensitivity <- ga_direct_and_culture_pos / total_culture_positive

cat("2. GA Direct Sensitivity:\n")
cat("   - GA direct+ AND any culture+:", ga_direct_and_culture_pos, "patients\n")
cat("   - Sensitivity:", round(ga_direct_sensitivity * 100, 2), "%\n\n")

# 3. BAL direct sensitivity
bal_direct_and_culture_pos <- hierarchical_analysis %>%
  filter(bal_direct_status == "pos" & any_culture_pos == TRUE) %>%
  nrow()

bal_direct_sensitivity <- bal_direct_and_culture_pos / total_culture_positive

cat("3. BAL Direct Sensitivity:\n") 
cat("   - BAL direct+ AND any culture+:", bal_direct_and_culture_pos, "patients\n")
cat("   - Sensitivity:", round(bal_direct_sensitivity * 100, 2), "%\n\n")

# Culture test sensitivity 

# 4. Expectoration culture sensitivity
expt_culture_positive_patients <- hierarchical_analysis %>%
  filter(expt_culture_status == "pos") %>%
  nrow()

expt_culture_sensitivity <- expt_culture_positive_patients / total_culture_positive

cat("4. Expectoration Culture Sensitivity:\n")
cat("   - Expt culture+ patients:", expt_culture_positive_patients, "patients\n")
cat("   - Sensitivity:", round(expt_culture_sensitivity * 100, 2), "%\n\n")

# 5. GA culture sensitivity
ga_culture_positive_patients <- hierarchical_analysis %>%
  filter(ga_culture_status == "pos") %>%
  nrow()

ga_culture_sensitivity <- ga_culture_positive_patients / total_culture_positive

cat("5. GA Culture Sensitivity:\n")
cat("   - GA culture+ patients:", ga_culture_positive_patients, "patients\n")
cat("   - Sensitivity:", round(ga_culture_sensitivity * 100, 2), "%\n\n")

# 6. BAL culture sensitivity
bal_culture_positive_patients <- hierarchical_analysis %>%
  filter(bal_culture_status == "pos") %>%
  nrow()

bal_culture_sensitivity <- bal_culture_positive_patients / total_culture_positive

cat("6. BAL Culture Sensitivity:\n")
cat("   - BAL culture+ patients:", bal_culture_positive_patients, "patients\n")
cat("   - Sensitivity:", round(bal_culture_sensitivity * 100, 2), "%\n\n")

# =============================================================================
# 계층적 알고리즘 효율성 계산
# =============================================================================

cat("=== 계층적 알고리즘 효율성 ===\n")

# 각 단계별 누적 진단 환자 수
cumulative_diagnosed <- c(
  expt_direct_diagnosed,
  expt_direct_diagnosed + ga_direct_diagnosed,
  expt_direct_diagnosed + ga_direct_diagnosed, bal_direct_diagnosed,
  expt_culture_diagnosed,
  expt_culture_diagnosed + ga_culture_diagnosed,
  expt_culture_diagnosed + ga_culture_diagnosed + bal_culture_diagnosed
)

step_names <- c(
  "After Expt Direct",
  "After GA Direct", 
  "After BAL Direct",
  "After Expt Culture",
  "After GA Culture",
  "After BAL CUlture"
)

# 각 단계별 sensitivity
cumulative_sensitivity <- cumulative_diagnosed / total_culture_positive * 100

algorithm_efficiency <- data.frame(
  Step = step_names,
  Patients_Diagnosed = cumulative_diagnosed,
  Cumulative_Sensitivity = round(cumulative_sensitivity, 2)
)

print("Hierarchical Algorithm Efficiency:")
print(algorithm_efficiency)

# =============================================================================
# 결과 요약표
# =============================================================================

sensitivity_summary <- data.frame(
  Test_Method = c("Expectoration_Direct", "GA_Direct", "BAL_Direct", 
                  "Expectoration_Culture", "GA_Culture", "BAL_Culture"),
  Patients_Diagnosed = c(expt_direct_diagnosed, ga_direct_diagnosed, bal_direct_diagnosed,
                         expt_culture_diagnosed, ga_culture_diagnosed, bal_culture_diagnosed),
  True_Positives = c(expt_direct_and_culture_pos, ga_direct_and_culture_pos, bal_direct_and_culture_pos,
                     expt_culture_positive_patients, ga_culture_positive_patients, bal_culture_positive_patients),
  Total_Culture_Positive = total_culture_positive,
  Sensitivity_Percent = round(c(expt_direct_sensitivity, ga_direct_sensitivity, bal_direct_sensitivity,
                                expt_culture_sensitivity, ga_culture_sensitivity, bal_culture_sensitivity) * 100, 2)
)

print("\nSensitivity Summary:")
print(sensitivity_summary)

# =============================================================================
# 결과 저장
# =============================================================================

results_list <- list(
  "Hierarchical_Diagnosed" = data.frame(
    Method = c("Expt_Direct", "GA_Direct", "BAL_Direct", "Expt_Culture", "GA_Culture", "BAL_Culture"),
    Patients_Diagnosed = c(expt_direct_diagnosed, ga_direct_diagnosed, bal_direct_diagnosed,
                           expt_culture_diagnosed, ga_culture_diagnosed, bal_culture_diagnosed)
  ),
  "Sensitivity_Summary" = sensitivity_summary,
  "Algorithm_Efficiency" = algorithm_efficiency,
  "Raw_Data" = hierarchical_analysis %>% 
    select(NIPAPHP, expt_direct_status, ga_direct_status, bal_direct_status,
           expt_culture_status, ga_culture_status, bal_culture_status, any_culture_pos)
)

write.xlsx(hierarchical_results, "output/Hierarchical_results.xlsx")
write.xlsx(results_list, "output/Hierarchical_Diagnostic_Analysis.xlsx")

cat("\n=== 최종 요약 ===\n")
cat("총 분석 환자:", nrow(hierarchical_analysis), "명\n")
cat("Any culture positive:", total_culture_positive, "명\n")
cat("전체 계층적 알고리즘으로 진단된 환자:", sum(cumulative_diagnosed), "명\n")
cat("최종 누적 sensitivity:", round(max(cumulative_sensitivity), 2), "%\n\n")

# 각 검사별 기여도 시각화용 데이터
contribution_data <- data.frame(
  Test = c("Expt Direct", "GA Direct", "BAL Direct", "Expt Culture", "GA Culture", "BAL Culture"),
  Additional_Cases = c(expt_direct_diagnosed, ga_direct_diagnosed, bal_direct_diagnosed,
                       expt_culture_diagnosed, ga_culture_diagnosed, bal_culture_diagnosed),
  Cumulative_Cases = cumulative_diagnosed
)

print("Each Test Contribution:")
print(contribution_data)




# =============================================================================
# modified CM
# =============================================================================

#=============================================================================
# Confusion Matrix: BAL culture vs GA culture
# 방법론: Cross-validation (Incorporation Bias 방지)
# 분석 대상: has_bal & has_ga (둘 다 받은 환자만)
# - BAL culture 평가 시 → GA culture를 reference
# - GA culture 평가 시 → BAL culture를 reference
#=============================================================================

library(dplyr)
library(openxlsx)

# ── 0. 공통 함수 ──────────────────────────────────────────────────────────────
calc_diagnostics <- function(tp, fp, fn, tn) {
  ci_prop <- function(x, n) {
    if (n == 0 || is.na(x) || is.na(n)) return(c(NA, NA))
    round(prop.test(x, n, conf.level = 0.95, correct = FALSE)$conf.int * 100, 1)
  }
  fmt <- function(val, ci) {
    paste0(round(val * 100, 1), "% (95% CI: ", ci[1], "–", ci[2], "%)")
  }
  
  n <- tp + fp + fn + tn
  if (n == 0) return(NULL)
  
  sens <- tp / (tp + fn);  sens_ci <- ci_prop(tp, tp + fn)
  spec <- tn / (tn + fp);  spec_ci <- ci_prop(tn, tn + fp)
  ppv  <- tp / (tp + fp);  ppv_ci  <- ci_prop(tp, tp + fp)
  npv  <- tn / (tn + fn);  npv_ci  <- ci_prop(tn, tn + fn)
  
  list(
    tp = tp, fp = fp, fn = fn, tn = tn, n = n,
    sensitivity = fmt(sens, sens_ci),
    specificity = fmt(spec, spec_ci),
    ppv         = fmt(ppv,  ppv_ci),
    npv         = fmt(npv,  npv_ci),
    sens_raw = round(sens * 100, 1), sens_ci = sens_ci,
    spec_raw = round(spec * 100, 1), spec_ci = spec_ci,
    ppv_raw  = round(ppv  * 100, 1), ppv_ci  = ppv_ci,
    npv_raw  = round(npv  * 100, 1), npv_ci  = npv_ci
  )
}

make_cm <- function(dat, index_col, ref_col) {
  tp <- sum( dat[[index_col]] &  dat[[ref_col]], na.rm = TRUE)
  fp <- sum( dat[[index_col]] & !dat[[ref_col]], na.rm = TRUE)
  fn <- sum(!dat[[index_col]] &  dat[[ref_col]], na.rm = TRUE)
  tn <- sum(!dat[[index_col]] & !dat[[ref_col]], na.rm = TRUE)
  calc_diagnostics(tp, fp, fn, tn)
}

# ── 1. 분석 대상: BAL & GA 둘 다 받은 환자만 ─────────────────────────────────
dat_both <- pat_nipaphp_integrated %>%
  filter(has_bal & has_ga) %>%
  mutate(
    bal_cult_pos = (bal_culture == "pos"),   # index: BAL culture
    ga_cult_pos  = (ga_culture  == "pos")    # index: GA culture
  ) %>%
  filter(!is.na(bal_cult_pos), !is.na(ga_cult_pos))

cat("분석 대상 환자 수 (BAL & GA 둘 다 받은 환자):", nrow(dat_both), "\n\n")

# ── 2. Confusion Matrix 계산 ──────────────────────────────────────────────────

# ① BAL culture (index) vs GA culture (reference)
cm_bal <- make_cm(dat_both, "bal_cult_pos", "ga_cult_pos")

# ② GA culture (index) vs BAL culture (reference)
cm_ga  <- make_cm(dat_both, "ga_cult_pos",  "bal_cult_pos")

# 결과 콘솔 출력
print_cm <- function(label, cm) {
  cat("=====", label, "=====\n")
  cat(sprintf("  TP=%d, FP=%d, FN=%d, TN=%d (N=%d)\n",
              cm$tp, cm$fp, cm$fn, cm$tn, cm$n))
  cat("  Sensitivity:", cm$sensitivity, "\n")
  cat("  Specificity:", cm$specificity, "\n")
  cat("  PPV        :", cm$ppv,         "\n")
  cat("  NPV        :", cm$npv,         "\n\n")
}

print_cm("① BAL culture vs GA culture (ref)", cm_bal)
print_cm("② GA culture vs BAL culture (ref)", cm_ga)

# ── 3. Excel 출력 ─────────────────────────────────────────────────────────────
wb <- createWorkbook()

sty <- list(
  title = createStyle(
    fontSize = 12, fontColour = "#FFFFFF", fgFill = "#1F3864",
    textDecoration = "bold", halign = "LEFT", wrapText = TRUE
  ),
  header = createStyle(
    fontSize = 10, fontColour = "#FFFFFF", fgFill = "#4472C4",
    textDecoration = "bold", halign = "CENTER", wrapText = TRUE,
    border = "TopBottomLeftRight", borderColour = "#FFFFFF"
  ),
  subheader = createStyle(
    fontSize = 10, fontColour = "#FFFFFF", fgFill = "#2F5496",
    textDecoration = "bold", halign = "CENTER",
    border = "TopBottomLeftRight", borderColour = "#FFFFFF"
  ),
  data = createStyle(
    fontSize = 10, halign = "CENTER",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  label = createStyle(
    fontSize = 10, halign = "LEFT",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  highlight = createStyle(
    fontSize = 10, halign = "CENTER", textDecoration = "bold",
    fgFill = "#FCE4D6",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  note = createStyle(fontSize = 9, textDecoration = "italic", wrapText = TRUE)
)

# ── 2×2 블록 작성 헬퍼 ────────────────────────────────────────────────────────
write_cm_block <- function(wb, ws, cm, title_txt,
                           index_label, ref_label,
                           sr, sc, sty) {
  n_cols_block <- 4
  
  # 블록 제목
  writeData(wb, ws, title_txt, startRow = sr, startCol = sc)
  mergeCells(wb, ws, cols = sc:(sc + n_cols_block - 1), rows = sr)
  addStyle(wb, ws, sty$title, rows = sr, cols = sc)
  setRowHeights(wb, ws, rows = sr, heights = 32)
  
  # Reference 헤더
  writeData(wb, ws, paste0("Reference: ", ref_label),
            startRow = sr + 1, startCol = sc + 1)
  mergeCells(wb, ws,
             cols = (sc + 1):(sc + n_cols_block - 1), rows = sr + 1)
  addStyle(wb, ws, sty$subheader, rows = sr + 1, cols = sc + 1)
  
  # 컬럼 헤더
  headers <- data.frame(
    A = paste0("Index: ", index_label),
    B = "Ref (+)", C = "Ref (−)", D = "Total"
  )
  writeData(wb, ws, headers,
            startRow = sr + 2, startCol = sc, colNames = FALSE)
  for (col in sc:(sc + n_cols_block - 1))
    addStyle(wb, ws, sty$header, rows = sr + 2, cols = col)
  
  # 2×2 데이터
  cm_data <- data.frame(
    Label   = c("Test (+)", "Test (−)", "Total"),
    Ref_pos = c(cm$tp,              cm$fn,              cm$tp + cm$fn),
    Ref_neg = c(cm$fp,              cm$tn,              cm$fp + cm$tn),
    Total   = c(cm$tp + cm$fp,      cm$fn + cm$tn,      cm$n)
  )
  for (i in seq_len(nrow(cm_data))) {
    r <- sr + 2 + i
    writeData(wb, ws, cm_data[i, , drop = FALSE],
              startRow = r, startCol = sc, colNames = FALSE)
    addStyle(wb, ws, sty$label,     rows = r, cols = sc)
    addStyle(wb, ws, sty$highlight, rows = r, cols = sc + 1)
    addStyle(wb, ws, sty$data,      rows = r, cols = sc + 2)
    addStyle(wb, ws, sty$data,      rows = r, cols = sc + 3)
  }
  
  # 성능 지표
  perf_sr <- sr + 7
  writeData(wb, ws, "Diagnostic Performance",
            startRow = perf_sr, startCol = sc)
  mergeCells(wb, ws,
             cols = sc:(sc + n_cols_block - 1), rows = perf_sr)
  addStyle(wb, ws, sty$subheader, rows = perf_sr, cols = sc)
  
  perf_df <- data.frame(
    Metric = c("Sensitivity", "Specificity", "PPV", "NPV"),
    Value  = c(cm$sensitivity, cm$specificity, cm$ppv, cm$npv)
  )
  writeData(wb, ws, perf_df,
            startRow = perf_sr + 1, startCol = sc,
            colNames = TRUE, rowNames = FALSE)
  addStyle(wb, ws, sty$header,
           rows = perf_sr + 1, cols = sc:(sc + 1))
  for (i in 1:4) {
    addStyle(wb, ws, sty$label, rows = perf_sr + 1 + i, cols = sc)
    addStyle(wb, ws, sty$data,  rows = perf_sr + 1 + i, cols = sc + 1)
  }
  # Value 열 병합 (읽기 편하도록)
  mergeCells(wb, ws,
             cols   = (sc + 1):(sc + n_cols_block - 1),
             rows   = (perf_sr + 2):(perf_sr + 5))
  
  setColWidths(wb, ws,
               cols   = sc:(sc + n_cols_block - 1),
               widths = c(16, 30, 12, 10))
}

# ── Sheet 1: Confusion Matrix ─────────────────────────────────────────────────
ws1 <- "Confusion_Matrix"
addWorksheet(wb, ws1)

write_cm_block(
  wb, ws1, cm_bal,
  title_txt    = "① BAL culture vs GA culture\n[Index: BAL culture | Ref: GA culture]",
  index_label  = "BAL culture",
  ref_label    = "GA culture",
  sr = 1, sc = 1, sty
)

write_cm_block(
  wb, ws1, cm_ga,
  title_txt    = "② GA culture vs BAL culture\n[Index: GA culture | Ref: BAL culture]",
  index_label  = "GA culture",
  ref_label    = "BAL culture",
  sr = 1, sc = 6, sty
)

# 각주
fn_row <- 16
writeData(wb, ws1,
          paste0(
            "Methodological note: Cross-validation approach applied to avoid ",
            "incorporation bias.\n",
            "BAL culture was evaluated against GA culture as reference, ",
            "and vice versa.\n",
            "Analysis restricted to patients who received both BAL and GA ",
            "(n=", nrow(dat_both), ").\n",
            "95% CI: Wilson score interval."
          ),
          startRow = fn_row)
mergeCells(wb, ws1, cols = 1:9, rows = fn_row:(fn_row + 3))
addStyle(wb, ws1, sty$note, rows = fn_row, cols = 1)
setRowHeights(wb, ws1, rows = fn_row, heights = 65)

# ── Sheet 2: 요약 비교 ────────────────────────────────────────────────────────
ws2 <- "Performance_Summary"
addWorksheet(wb, ws2)

fmt_ci <- function(val, ci) paste0(val, "% (", ci[1], "–", ci[2], "%)")

summary_df <- data.frame(
  Analysis   = c("① BAL culture vs GA culture",
                 "② GA culture vs BAL culture"),
  Index_test = c("BAL culture", "GA culture"),
  Reference  = c("GA culture",  "BAL culture"),
  N  = c(cm_bal$n,  cm_ga$n),
  TP = c(cm_bal$tp, cm_ga$tp),
  FP = c(cm_bal$fp, cm_ga$fp),
  FN = c(cm_bal$fn, cm_ga$fn),
  TN = c(cm_bal$tn, cm_ga$tn),
  Sensitivity = c(
    fmt_ci(cm_bal$sens_raw, cm_bal$sens_ci),
    fmt_ci(cm_ga$sens_raw,  cm_ga$sens_ci)
  ),
  Specificity = c(
    fmt_ci(cm_bal$spec_raw, cm_bal$spec_ci),
    fmt_ci(cm_ga$spec_raw,  cm_ga$spec_ci)
  ),
  PPV = c(
    fmt_ci(cm_bal$ppv_raw, cm_bal$ppv_ci),
    fmt_ci(cm_ga$ppv_raw,  cm_ga$ppv_ci)
  ),
  NPV = c(
    fmt_ci(cm_bal$npv_raw, cm_bal$npv_ci),
    fmt_ci(cm_ga$npv_raw,  cm_ga$npv_ci)
  ),
  stringsAsFactors = FALSE
)

writeData(wb, ws2,
          "Diagnostic Performance Summary: BAL culture vs GA culture",
          startRow = 1)
mergeCells(wb, ws2, cols = 1:ncol(summary_df), rows = 1)
addStyle(wb, ws2, sty$title, rows = 1, cols = 1)

writeData(wb, ws2, summary_df,
          startRow = 2, colNames = TRUE, rowNames = FALSE)
addStyle(wb, ws2, sty$header, rows = 2, cols = 1:ncol(summary_df))
for (r in 3:(2 + nrow(summary_df))) {
  addStyle(wb, ws2, sty$label, rows = r, cols = 1:3)
  for (col in 4:ncol(summary_df))
    addStyle(wb, ws2, sty$data, rows = r, cols = col)
}
setColWidths(wb, ws2,
             cols   = 1:ncol(summary_df),
             widths = c(28, 14, 14, 6, 6, 6, 6, 6, 22, 22, 22, 22))

# 각주
fn_row2 <- 5
writeData(wb, ws2,
          paste0(
            "Cross-validation approach: BAL evaluated against GA culture, ",
            "GA evaluated against BAL culture.\n",
            "95% CI: Wilson score interval. ",
            "N=", nrow(dat_both), " (patients with both BAL and GA)."
          ),
          startRow = fn_row2)
mergeCells(wb, ws2,
           cols = 1:ncol(summary_df),
           rows = fn_row2:(fn_row2 + 1))
addStyle(wb, ws2, sty$note, rows = fn_row2, cols = 1)
setRowHeights(wb, ws2, rows = fn_row2, heights = 35)

# ── 저장 ──────────────────────────────────────────────────────────────────────
saveWorkbook(wb, "output/CM/Confusion_Matrix_BAL_vs_GA.xlsx", overwrite = TRUE)
cat("✓ 저장 완료 → output/CM/Confusion_Matrix_BAL_vs_GA.xlsx\n")




#=============================================================================
# Logistic Regression + ROC Analysis
# 목적: BAL vs GA culture positivity 예측 인자 분석
# 대상: BAL & GA 둘 다 받은 환자 (paired)
#=============================================================================

library(dplyr)
library(openxlsx)
#install.packages(c("pROC", "ResourceSelection", "car"))
library(pROC)               # ROC, AUC
library(ResourceSelection)  # Hosmer-Lemeshow goodness-of-fit
library(car)                # VIF (multicollinearity)

# ── 0. 공통 함수 ──────────────────────────────────────────────────────────────
fmt_p <- function(p) {
  if (is.na(p))  return("N/A")
  if (p < 0.001) return("<0.001")
  formatC(p, digits = 3, format = "f")
}

# ── 1. 분석 데이터 준비 ───────────────────────────────────────────────────────
# Logistic regression용: BAL only + GA only (strictly)
# 종속변수: culture positive (pos_cult)
# 독립변수: sample_group (BAL vs GA), age, sex

dat_logit <- pat_nipaphp_integrated %>%
  mutate(
    sample_group = case_when(
      has_bal & !has_ga & !has_expt & !has_others ~ "BAL",
      has_ga & !has_bal & !has_expt & !has_others ~ "GA",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(sample_group)) %>%
  mutate(
    # 종속변수를 검체별 culture 결과로 명확히 분리
    outcome = case_when(
      sample_group == "BAL" ~ as.integer(bal_culture == "pos"),
      sample_group == "GA"  ~ as.integer(ga_culture  == "pos")
    ),
    sample_group = factor(sample_group, levels = c("GA", "BAL")),
    age_scaled   = scale(age)[, 1],
    sex_male     = as.integer(sex == "M"),
    age_group_65 = as.integer(age >= 65)
  ) %>%
  filter(!is.na(outcome), !is.na(age), !is.na(sex))

cat("Logistic regression 분석 대상:\n")
cat("  Total:", nrow(dat_logit), "\n")
cat("  BAL only:", sum(dat_logit$sample_group == "BAL"), "\n")
cat("  GA only: ", sum(dat_logit$sample_group == "GA"),  "\n")
cat("  Culture positive:", sum(dat_logit$outcome), "\n\n")

# ── 2. Logistic Regression ────────────────────────────────────────────────────

# Model 1: Unadjusted (sample type only)
model_unadj <- glm(outcome ~ sample_group,
                   data   = dat_logit,
                   family = binomial(link = "logit"))

# Model 2: Adjusted (sample type + age + sex)
model_adj <- glm(outcome ~ sample_group + age_scaled + sex_male,
                 data   = dat_logit,
                 family = binomial(link = "logit"))

# Model 3: Full (age group 추가)
model_full <- glm(outcome ~ sample_group + age_scaled + sex_male + age_group_65,
                  data   = dat_logit,
                  family = binomial(link = "logit"))

# ── 3. 결과 추출 함수 ─────────────────────────────────────────────────────────
extract_logit_results <- function(model, label) {
  coef_tbl  <- summary(model)$coefficients
  or        <- exp(coef(model))
  ci        <- exp(confint(model))     # profile likelihood CI
  
  result_df <- data.frame(
    Model     = label,
    Variable  = rownames(coef_tbl),
    OR        = round(or, 3),
    CI_lower  = round(ci[, 1], 3),
    CI_upper  = round(ci[, 2], 3),
    p_value   = sapply(coef_tbl[, 4], fmt_p),
    stringsAsFactors = FALSE
  ) %>%
    mutate(
      OR_CI   = paste0(OR, " (", CI_lower, "–", CI_upper, ")"),
      sig     = case_when(
        coef_tbl[, 4] < 0.001 ~ "***",
        coef_tbl[, 4] < 0.01  ~ "**",
        coef_tbl[, 4] < 0.05  ~ "*",
        coef_tbl[, 4] < 0.10  ~ ".",
        TRUE                   ~ ""
      )
    )
  result_df
}

res_unadj <- extract_logit_results(model_unadj, "Unadjusted")
res_adj   <- extract_logit_results(model_adj,   "Adjusted")
res_full  <- extract_logit_results(model_full,  "Full")

cat("=== Logistic Regression Results ===\n\n")
cat("── Model 1: Unadjusted ──\n");   print(res_unadj[, c("Variable","OR_CI","p_value","sig")])
cat("\n── Model 2: Adjusted ──\n");   print(res_adj[,   c("Variable","OR_CI","p_value","sig")])
cat("\n── Model 3: Full ──\n");       print(res_full[,  c("Variable","OR_CI","p_value","sig")])

#=============================================================================
# 1. GA culture positivity를 outcome으로 한 Logistic Regression
#    (GA only 환자 대상)
# 2. Paired (Conditional) Logistic Regression
#    (BAL & GA 둘 다 받은 환자 대상)
#=============================================================================

library(dplyr)
library(openxlsx)
library(pROC)
library(ResourceSelection)
library(car)
#install.packages("survival")
library(survival)    # clogit (conditional logistic regression)

# ── 0. 공통 함수 ──────────────────────────────────────────────────────────────
fmt_p <- function(p) {
  if (is.na(p))  return("N/A")
  if (p < 0.001) return("<0.001")
  formatC(p, digits = 3, format = "f")
}

extract_logit_results <- function(model, label, model_type = "standard") {
  if (model_type == "standard") {
    coef_tbl <- summary(model)$coefficients
    or       <- exp(coef(model))
    ci       <- exp(suppressMessages(confint(model)))
  } else {
    # conditional logistic (clogit)
    coef_tbl <- summary(model)$coefficients
    or       <- exp(coef(model))
    ci       <- exp(suppressMessages(confint(model)))
  }
  
  data.frame(
    Model    = label,
    Variable = rownames(coef_tbl),
    OR       = round(or, 3),
    CI_lower = round(ci[, 1], 3),
    CI_upper = round(ci[, 2], 3),
    p_value  = sapply(coef_tbl[, ncol(coef_tbl)], fmt_p),
    sig = case_when(
      coef_tbl[, ncol(coef_tbl)] < 0.001 ~ "***",
      coef_tbl[, ncol(coef_tbl)] < 0.01  ~ "**",
      coef_tbl[, ncol(coef_tbl)] < 0.05  ~ "*",
      coef_tbl[, ncol(coef_tbl)] < 0.10  ~ ".",
      TRUE                                ~ ""
    ),
    stringsAsFactors = FALSE
  ) %>%
    mutate(
      OR_CI = paste0(OR, " (95% CI: ", CI_lower, "–", CI_upper, ")")
    )
}

#=============================================================================
# PART 1. GA culture positivity ~ 예측 인자
#          대상: GA only (strictly) 환자
#=============================================================================

# ── 1-1. 데이터 준비 ──────────────────────────────────────────────────────────
dat_ga_only <- pat_nipaphp_integrated %>%
  filter(has_ga & !has_bal & !has_expt & !has_others) %>%
  mutate(
    outcome      = as.integer(ga_culture == "pos"),  # GA culture positive
    age_scaled   = scale(age)[, 1],
    sex_male     = as.integer(sex == "M"),
    age_group_65 = as.integer(age >= 65)
  ) %>%
  filter(!is.na(outcome), !is.na(age), !is.na(sex))

cat("=== PART 1: GA only 환자 ===\n")
cat("N:", nrow(dat_ga_only), "\n")
cat("GA culture positive:", sum(dat_ga_only$outcome),
    paste0("(", round(mean(dat_ga_only$outcome)*100,1), "%)\n\n"))

# ── 1-2. Logistic Regression (GA outcome) ────────────────────────────────────
ga_model_unadj <- glm(outcome ~ age_scaled,
                      data = dat_ga_only, family = binomial())

ga_model_adj   <- glm(outcome ~ age_scaled + sex_male,
                      data = dat_ga_only, family = binomial())

ga_model_full  <- glm(outcome ~ age_scaled + sex_male + age_group_65,
                      data = dat_ga_only, family = binomial())

res_ga_unadj <- extract_logit_results(ga_model_unadj, "Unadjusted")
res_ga_adj   <- extract_logit_results(ga_model_adj,   "Adjusted")
res_ga_full  <- extract_logit_results(ga_model_full,  "Full")

cat("── GA Model 1: Unadjusted ──\n")
print(res_ga_unadj[, c("Variable", "OR_CI", "p_value", "sig")])
cat("\n── GA Model 2: Adjusted ──\n")
print(res_ga_adj[,   c("Variable", "OR_CI", "p_value", "sig")])
cat("\n── GA Model 3: Full ──\n")
print(res_ga_full[,  c("Variable", "OR_CI", "p_value", "sig")])

# ── 1-3. 모델 적합도 ──────────────────────────────────────────────────────────
ga_model_fit <- data.frame(
  Model = c("Unadjusted", "Adjusted", "Full"),
  AIC   = round(c(AIC(ga_model_unadj),
                  AIC(ga_model_adj),
                  AIC(ga_model_full)), 2),
  BIC   = round(c(BIC(ga_model_unadj),
                  BIC(ga_model_adj),
                  BIC(ga_model_full)), 2)
)

ga_hl <- hoslem.test(dat_ga_only$outcome,
                     fitted(ga_model_adj), g = 10)

cat("\n=== GA Model Fit ===\n")
print(ga_model_fit)
cat(sprintf("\nHosmer-Lemeshow: χ²=%.3f, p=%s → %s\n",
            ga_hl$statistic, fmt_p(ga_hl$p.value),
            ifelse(ga_hl$p.value > 0.05, "Good fit", "Poor fit")))

# ── 1-4. ROC (GA model) ───────────────────────────────────────────────────────
dat_ga_only <- dat_ga_only %>%
  mutate(
    pred_ga_unadj = predict(ga_model_unadj, type = "response"),
    pred_ga_adj   = predict(ga_model_adj,   type = "response"),
    pred_ga_full  = predict(ga_model_full,  type = "response")
  )

roc_ga_unadj <- roc(dat_ga_only$outcome, dat_ga_only$pred_ga_unadj,
                    ci = TRUE, quiet = TRUE)
roc_ga_adj   <- roc(dat_ga_only$outcome, dat_ga_only$pred_ga_adj,
                    ci = TRUE, quiet = TRUE)
roc_ga_full  <- roc(dat_ga_only$outcome, dat_ga_only$pred_ga_full,
                    ci = TRUE, quiet = TRUE)

print_auc <- function(label, roc_obj) {
  ci_v <- ci(roc_obj)
  cat(sprintf("  %s: AUC=%.3f (95%% CI: %.3f–%.3f)\n",
              label, auc(roc_obj), ci_v[1], ci_v[3]))
}

cat("\n=== GA Model ROC ===\n")
print_auc("Unadjusted", roc_ga_unadj)
print_auc("Adjusted",   roc_ga_adj)
print_auc("Full",       roc_ga_full)

#=============================================================================
# PART 2. Paired (Conditional) Logistic Regression
#          대상: BAL & GA 둘 다 받은 환자 (paired design)
#          각 환자 내에서 BAL result vs GA result를 비교
#=============================================================================

# ── 2-1. Long format 변환 ─────────────────────────────────────────────────────
# 각 환자당 2행: BAL row + GA row
dat_paired <- pat_nipaphp_integrated %>%
  filter(has_bal & has_ga) %>%
  filter(!is.na(bal_culture), !is.na(ga_culture),
         !is.na(age), !is.na(sex)) %>%
  mutate(patient_id = row_number())   # stratum ID

# BAL 행
dat_bal_row <- dat_paired %>%
  mutate(
    outcome       = as.integer(bal_culture == "pos"),
    specimen_BAL  = 1L,               # BAL = 1 (GA = 0이 reference)
    age_scaled    = scale(age)[, 1],
    sex_male      = as.integer(sex == "M"),
    age_group_65  = as.integer(age >= 65)
  ) %>%
  select(patient_id, outcome, specimen_BAL,
         age_scaled, sex_male, age_group_65)

# GA 행
dat_ga_row <- dat_paired %>%
  mutate(
    outcome       = as.integer(ga_culture == "pos"),
    specimen_BAL  = 0L,               # GA = reference
    age_scaled    = scale(age)[, 1],
    sex_male      = as.integer(sex == "M"),
    age_group_65  = as.integer(age >= 65)
  ) %>%
  select(patient_id, outcome, specimen_BAL,
         age_scaled, sex_male, age_group_65)

# 합치기 (long format)
dat_long <- bind_rows(dat_bal_row, dat_ga_row) %>%
  arrange(patient_id)

cat("\n=== PART 2: Paired Analysis ===\n")
cat("Paired patients:", length(unique(dat_long$patient_id)), "\n")
cat("Total rows (2 per patient):", nrow(dat_long), "\n\n")

# ── 2-2. Conditional Logistic Regression (clogit) ────────────────────────────
# strata(patient_id)로 환자 내 매칭

# Model 1: specimen type만
paired_model_unadj <- clogit(
  outcome ~ specimen_BAL + strata(patient_id),
  data = dat_long
)

# Model 2: specimen + age + sex
# 주의: clogit에서 patient-level 변수는 strata 내에서 변하지 않으므로
#       age, sex는 자동으로 통제되어 추정 불가 → specimen_BAL만 유의미
paired_model_adj <- clogit(
  outcome ~ specimen_BAL + age_scaled + sex_male + strata(patient_id),
  data = dat_long
)

# 결과 출력
cat("── Paired Model 1: Unadjusted (specimen type only) ──\n")
print(summary(paired_model_unadj)$coefficients)

cat("\n── Paired Model 2: With age & sex ──\n")
print(summary(paired_model_adj)$coefficients)

# 결과 추출
res_paired_unadj <- extract_logit_results(
  paired_model_unadj, "Paired Unadjusted", model_type = "conditional"
)
res_paired_adj   <- extract_logit_results(
  paired_model_adj,   "Paired Adjusted",   model_type = "conditional"
)

cat("\n── Paired Model 결과 요약 ──\n")
bind_rows(res_paired_unadj, res_paired_adj) %>%
  filter(Variable == "specimen_BAL") %>%
  select(Model, OR_CI, p_value, sig) %>%
  print()

# ── 2-3. 일반 vs Paired 결과 비교 ────────────────────────────────────────────
cat("\n=== Standard vs Paired Logistic Regression 비교 ===\n")
cat("(BAL vs GA, culture positivity)\n\n")

# 이전 standard model (BAL only vs GA only)
dat_std <- pat_nipaphp_integrated %>%
  mutate(
    sample_group = case_when(
      has_bal & !has_ga & !has_expt & !has_others ~ "BAL",
      has_ga & !has_bal & !has_expt & !has_others ~ "GA",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(sample_group)) %>%
  mutate(
    outcome      = case_when(
      sample_group == "BAL" ~ as.integer(bal_culture == "pos"),
      sample_group == "GA"  ~ as.integer(ga_culture  == "pos")
    ),
    sample_BAL   = as.integer(sample_group == "BAL"),
    sample_group = factor(sample_group, levels = c("GA", "BAL")),
    age_scaled   = scale(age)[, 1],
    sex_male     = as.integer(sex == "M")
  ) %>%
  filter(!is.na(outcome), !is.na(age), !is.na(sex))

std_model <- glm(outcome ~ sample_BAL,
                 data = dat_std, family = binomial())

comparison_df <- data.frame(
  Method = c("Standard logistic\n(BAL only vs GA only)",
             "Paired conditional logistic\n(BAL & GA, same patient)"),
  N = c(nrow(dat_std),
        length(unique(dat_long$patient_id))),
  OR_BAL_vs_GA = c(
    round(exp(coef(std_model)["sample_BAL"]), 3),
    round(exp(coef(paired_model_unadj)["specimen_BAL"]), 3)
  ),
  p_value = c(
    fmt_p(summary(std_model)$coefficients["sample_BAL", 4]),
    fmt_p(summary(paired_model_unadj)$coefficients["specimen_BAL", 5])
  ),
  stringsAsFactors = FALSE
)
print(comparison_df)

#=============================================================================
# Excel 출력
#=============================================================================
wb <- createWorkbook()

sty <- list(
  title = createStyle(
    fontSize = 12, fontColour = "#FFFFFF", fgFill = "#1F3864",
    textDecoration = "bold", halign = "LEFT", wrapText = TRUE
  ),
  header = createStyle(
    fontSize = 10, fontColour = "#FFFFFF", fgFill = "#4472C4",
    textDecoration = "bold", halign = "CENTER", wrapText = TRUE,
    border = "TopBottomLeftRight", borderColour = "#FFFFFF"
  ),
  subheader = createStyle(
    fontSize = 10, fontColour = "#FFFFFF", fgFill = "#2F5496",
    textDecoration = "bold", halign = "CENTER",
    border = "TopBottomLeftRight", borderColour = "#FFFFFF"
  ),
  data = createStyle(
    fontSize = 10, halign = "CENTER",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  label = createStyle(
    fontSize = 10, halign = "LEFT",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  sig = createStyle(
    fontSize = 10, halign = "CENTER", textDecoration = "bold",
    fontColour = "#C00000",
    border = "TopBottomLeftRight", borderColour = "#D9D9D9"
  ),
  note = createStyle(fontSize = 9, textDecoration = "italic", wrapText = TRUE)
)

write_section <- function(wb, ws, df, sr, title_txt, n_cols = NULL, sty) {
  nc <- if (is.null(n_cols)) ncol(df) else n_cols
  writeData(wb, ws, title_txt, startRow = sr)
  mergeCells(wb, ws, cols = 1:nc, rows = sr)
  addStyle(wb, ws, sty$title, rows = sr, cols = 1)
  sr <- sr + 1
  
  writeData(wb, ws, df, startRow = sr, colNames = TRUE, rowNames = FALSE)
  addStyle(wb, ws, sty$header, rows = sr, cols = 1:ncol(df))
  for (r in (sr + 1):(sr + nrow(df))) {
    addStyle(wb, ws, sty$label, rows = r, cols = 1)
    for (col in 2:ncol(df))
      addStyle(wb, ws, sty$data, rows = r, cols = col)
  }
  sr + nrow(df) + 2
}

# ── Sheet 1: GA Logistic Regression ──────────────────────────────────────────
ws1 <- "GA_Logistic_Regression"
addWorksheet(wb, ws1)

all_ga_res <- bind_rows(res_ga_unadj, res_ga_adj, res_ga_full) %>%
  filter(Variable != "(Intercept)") %>%
  select(Model, Variable,
         "OR (95% CI)" = OR_CI,
         "p-value"     = p_value,
         "Sig."        = sig)

nr <- write_section(wb, ws1, all_ga_res, sr = 1,
                    title_txt = "GA Culture Positivity: Logistic Regression",
                    sty = sty)

# 모델 적합도
nr <- write_section(wb, ws1, ga_model_fit, sr = nr,
                    title_txt = "Model Fit (AIC/BIC)", sty = sty)

# HL test
hl_df <- data.frame(
  Test      = "Hosmer-Lemeshow (Adjusted)",
  "chi-sq"  = round(ga_hl$statistic, 3),
  df        = ga_hl$parameter,
  "p-value" = fmt_p(ga_hl$p.value),
  Result    = ifelse(ga_hl$p.value > 0.05, "Good fit", "Poor fit"),
  check.names = FALSE, stringsAsFactors = FALSE
)
nr <- write_section(wb, ws1, hl_df, sr = nr,
                    title_txt = "Hosmer-Lemeshow Test", sty = sty)

# AUC
auc_df <- data.frame(
  Model = c("Unadjusted", "Adjusted", "Full"),
  AUC   = c(
    paste0(round(auc(roc_ga_unadj),3),
           " (", round(ci(roc_ga_unadj)[1],3),
           "–", round(ci(roc_ga_unadj)[3],3), ")"),
    paste0(round(auc(roc_ga_adj),3),
           " (", round(ci(roc_ga_adj)[1],3),
           "–", round(ci(roc_ga_adj)[3],3), ")"),
    paste0(round(auc(roc_ga_full),3),
           " (", round(ci(roc_ga_full)[1],3),
           "–", round(ci(roc_ga_full)[3],3), ")")
  ),
  stringsAsFactors = FALSE
)
colnames(auc_df) <- c("Model", "AUC (95% CI)")
write_section(wb, ws1, auc_df, sr = nr,
              title_txt = "ROC / AUC", sty = sty)

setColWidths(wb, ws1, cols = 1:5, widths = c(16, 22, 30, 12, 8))

# ── Sheet 2: Paired Logistic Regression ──────────────────────────────────────
ws2 <- "Paired_Logistic_Regression"
addWorksheet(wb, ws2)

all_paired_res <- bind_rows(res_paired_unadj, res_paired_adj) %>%
  filter(Variable != "(Intercept)") %>%
  select(Model, Variable,
         "OR (95% CI)" = OR_CI,
         "p-value"     = p_value,
         "Sig."        = sig)

nr2 <- write_section(
  wb, ws2, all_paired_res, sr = 1,
  title_txt = paste0(
    "Paired Conditional Logistic Regression\n",
    "(BAL vs GA, same patient — strata by patient ID)"
  ),
  sty = sty
)

# Standard vs Paired 비교
comp_df <- data.frame(
  Method       = c("Standard logistic (BAL only vs GA only)",
                   "Paired conditional logistic (BAL & GA, same patient)"),
  N            = c(nrow(dat_std),
                   length(unique(dat_long$patient_id))),
  "OR (BAL vs GA)" = c(
    round(exp(coef(std_model)["sample_BAL"]), 3),
    round(exp(coef(paired_model_unadj)["specimen_BAL"]), 3)
  ),
  "p-value"    = c(
    fmt_p(summary(std_model)$coefficients["sample_BAL", 4]),
    fmt_p(summary(paired_model_unadj)$coefficients["specimen_BAL", 5])
  ),
  check.names = FALSE, stringsAsFactors = FALSE
)
nr2 <- write_section(
  wb, ws2, comp_df, sr = nr2,
  title_txt = "Standard vs Paired: 결과 비교",
  sty = sty
)

# 각주: paired logistic 방법론 설명
writeData(wb, ws2, paste0(
  "Paired conditional logistic regression (clogit): ",
  "Each patient contributes two observations (BAL and GA). ",
  "Patient ID is used as the stratum, effectively controlling for ",
  "all patient-level confounders (age, sex, disease severity, etc.). ",
  "Note: time-invariant covariates within strata (age, sex) cannot be ",
  "estimated in conditional logistic regression and are absorbed ",
  "into the stratum fixed effect."
), startRow = nr2)
mergeCells(wb, ws2, cols = 1:5, rows = nr2:(nr2 + 3))
addStyle(wb, ws2, sty$note, rows = nr2, cols = 1)
setRowHeights(wb, ws2, rows = nr2, heights = 65)
setColWidths(wb, ws2, cols = 1:5, widths = c(20, 30, 20, 12, 8))

saveWorkbook(wb, "output/GA_Paired_Logistic.xlsx", overwrite = TRUE)
cat("\n✓ 저장 완료 → output/GA_Paired_Logistic.xlsx\n")

#=============================================================================
# Paired clogit 검증: McNemar's Test
# (clogit outcome ~ specimen_BAL + strata(patient_id) 와 동치)
#=============================================================================

# ── 1. 검증 대상: clogit과 '완전히 동일한' 환자 집합 사용 ──────────────────
#    (dat_paired = has_bal & has_ga & !is.na(bal/ga culture, age, sex))
dat_mcnemar <- dat_paired %>%
  mutate(
    BAL = factor(if_else(bal_culture == "pos", "pos", "neg"), levels = c("pos","neg")),
    GA  = factor(if_else(ga_culture  == "pos", "pos", "neg"), levels = c("pos","neg"))
  )

# ── 2. Paired 2×2 분할표 (행 = BAL, 열 = GA) ───────────────────────────────
paired_tab <- table(BAL = dat_mcnemar$BAL, GA = dat_mcnemar$GA)
cat("=== Paired 2×2 table (BAL culture × GA culture) ===\n")
print(paired_tab)

# 불일치쌍 (discordant pairs) 추출
b <- paired_tab["pos","neg"]   # BAL+ / GA−  : BAL만 양성
c <- paired_tab["neg","pos"]   # BAL− / GA+  : GA만 양성
cat(sprintf("\nDiscordant pairs: b (BAL+/GA−)=%d,  c (BAL−/GA+)=%d,  total=%d\n",
            b, c, b + c))

# ── 3. McNemar's Test (3가지 버전) ─────────────────────────────────────────
mc_asym <- mcnemar.test(paired_tab, correct = FALSE)  # 점근(연속성 보정 X) ← clogit score test와 동치
mc_cc   <- mcnemar.test(paired_tab, correct = TRUE)   # 연속성 보정
mc_exact <- binom.test(b, b + c, p = 0.5)             # 정확검정(이항)

cat("\n--- McNemar (asymptotic, no CC) ---\n"); print(mc_asym)
cat("--- McNemar (continuity-corrected) ---\n");  print(mc_cc)
cat("--- Exact McNemar (binomial) ---\n");        print(mc_exact)

# ── 4. clogit OR 과의 동치성 확인 ──────────────────────────────────────────
#    이론: 1:1 paired clogit 의 OR = b / c
or_mcnemar <- b / c
or_clogit  <- exp(coef(paired_model_unadj)["specimen_BAL"])

validation <- data.frame(
  Quantity = c("OR (BAL vs GA)", "p-value"),
  McNemar  = c(round(or_mcnemar, 3),
               formatC(mc_asym$p.value, format = "g", digits = 3)),
  clogit   = c(round(or_clogit, 3),
               formatC(summary(paired_model_unadj)$coefficients["specimen_BAL", 5],
                       format = "g", digits = 3)),
  stringsAsFactors = FALSE
)
cat("\n=== Validation: McNemar vs clogit ===\n")
print(validation)

# 일관성 자동 점검
if (abs(or_mcnemar - or_clogit) < 0.01) {
  cat("\n✓ OR 일치: clogit 결과가 McNemar 불일치쌍 비(b/c)로 재현됨 → paired 분석 타당\n")
} else {
  cat("\n⚠ OR 불일치: 데이터 필터/결측 처리 확인 필요\n")
}