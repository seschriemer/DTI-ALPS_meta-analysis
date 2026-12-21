# =============================================================================
# Title: Diffusion Tensor Imaging Along Perivascular Spaces (DTI-ALPS): What 
# could it mean?
# Subtitle: Data preparation: package loading, data import, and data cleaning.
# =============================================================================


# Load packages ---------------------------------------------------------------
library(ggplot2)
library(ggbeeswarm)
library(foreign)
library(metafor)
library(tidyr)
library(meta)
library(dplyr)
library(RColorBrewer) 
library(stringr)
library(tibble)
library(scales)
library(skimr)
library(extrafont)
library(patchwork)


# Import data -----------------------------------------------------------------
data_raw <- foreign::read.spss(
  "Data/dti-alps_review_dataset.sav",
  use.value.labels = TRUE,
  to.data.frame = TRUE,
  use.missings = TRUE
)


# Data cleaning ---------------------------------------------------------------

# Create a working copy while retaining the original imported dataset.
data_clean <- data_raw


# Recode user-defined SPSS missing values as NA in R.
data_clean$Handedness[data_clean$Handedness == 999] <- NA
data_clean$Hemisphere[data_clean$Hemisphere == 999] <- NA
data_clean$ROI_size[data_clean$ROI_size == 999] <- NA
data_clean$ROI_size_categorical[data_clean$ROI_size_categorical == 999] <- NA
data_clean$Bvalue[data_clean$Bvalue == 999] <- NA
data_clean$Geo_cohort[data_clean$Geo_cohort == 999] <- NA
data_clean$study_design[data_clean$study_design == 999] <- NA
data_clean$D_unit[data_clean$D_unit == 999] <- NA


# Assign a study label to each study ID.
data_clean <- data_clean %>%
  mutate(ID = str_trim(ID))

data_clean <- data_clean %>%
  mutate(Study_name = case_when(
    ID == "1A" ~ "Taoka et al, 2017",
    ID == "1B" ~ "Taoka et al, 2017",
    ID == "2A" ~ "Yang et al, 2020",
    ID == "2B" ~ "Yang et al, 2020",
    ID == "3" ~ "Bae et al, 2020",
    ID == "4" ~ "Steward et al, 2021",
    ID == "5" ~ "Chen et al, 2021",
    ID == "6" ~ "McKnight et al, 2021",
    ID == "8" ~ "Toh et al, 2021",
    ID == "9" ~ "Toh et al, 2021",    
    ID == "10" ~ "Ma et al, 2021",
    ID == "11" ~ "Siow et al, 2022",
    ID == "12" ~ "Lee et al, 2021",
    ID == "13" ~ "Lee et al, 2022",
    ID == "14" ~ "Liu et al, 2022",
    ID == "15" ~ "Lee et al, 2022",    
    ID == "16" ~ "Heo et al, 2022",    
    ID == "17" ~ "Lee et al, 2022",     
    ID == "19" ~ "Si et al, 2022", 
    ID == "20" ~ "Lee et al, 2022", 
    ID == "21" ~ "Kim et al, 2022",
    ID == "22" ~ "Cacciaguerra et al, 2022", 
    ID == "23" ~ "Roy et al, 2022", 
    ID == "24" ~ "Lee et al, 2022", 
    ID == "25" ~ "Zhang et al, 2022", 
    ID == "26" ~ "Lee et al, 2022",    
    ID == "27" ~ "Heo et al, 2022", 
    ID == "28" ~ "Ota et al, 2022",    
    ID == "29" ~ "Cai et al, 2022",     
    ID == "30" ~ "Hsu et al, 2022", 
    ID == "31" ~ "Park et al, 2022", 
    ID == "32" ~ "Ruan et al, 2022", 
    ID == "33" ~ "Song et al, 2022", 
    ID == "35" ~ "Li et al, 2022", 
    ID == "36" ~ "Gumeler et al, 2022", 
    ID == "37" ~ "Shen et al, 2022", 
    ID == "38" ~ "Gu et al, 2022", 
    ID == "39" ~ "Andica et al, 2023", 
    ID == "40" ~ "Kim et al, 2023", 
    ID == "41" ~ "Qin et al, 2023",    
    ID == "42" ~ "Morita et al, 2023", 
    ID == "43" ~ "Lin et al, 2023", 
    ID == "44" ~ "Ota et al, 2023", 
    ID == "45" ~ "Li et al, 2023", 
    ID == "46" ~ "Zhang et al, 2023", 
    ID == "47" ~ "Hsiao et al, 2023", 
    ID == "48" ~ "Tian et al, 2023", 
    ID == "49" ~ "Qin et al, 2023", 
    ID == "50" ~ "Liang et al, 2023", 
    ID == "52" ~ "Chang et al, 2023", 
    ID == "53" ~ "Zhang et al, 2023", 
    ID == "54" ~ "Bae et al, 2023", 
    ID == "56" ~ "Jiang et al, 2023", 
    ID == "57" ~ "Joo et al, 2023", 
    ID == "58" ~ "Saito et al, 2023", 
    ID == "59" ~ "Yang et al, 2023", 
    ID == "60" ~ "Han et al, 2023", 
    ID == "61" ~ "Zhao et al, 2023",  
    ID == "63" ~ "Saito et al, 2023", 
    ID == "64" ~ "Wang et al, 2023", 
    ID == "65" ~ "Wei et al, 2023", 
    ID == "66" ~ "Bae et al, 2023",     
    ID == "67" ~ "Park et al, 2023",
    ID == "68" ~ "Ornello et al, 2023", 
    ID == "69" ~ "Zhang et al, 2023",     
    ID == "70" ~ "Chen et al, 2023",     
    ID == "72" ~ "Xu et al, 2023",
    ID == "73" ~ "Park et al, 2023", 
    ID == "74" ~ "Georgiopoulos et al, 2023", 
    ID == "75" ~ "Meng et al, 2023",
    ID == "76" ~ "Wang et al, 2023", 
    ID == "77" ~ "Lee et al, 2023", 
    ID == "78" ~ "Kim et al, 2023", 
    ID == "79" ~ "Ke et al, 2023", 
    ID == "80" ~ "Tang et al, 2022",
    ID == "81" ~ "Lee et al, 2021", 
    ID == "82" ~ "Wang et al, 2022",  
    ID == "83" ~ "Yokota et al, 2019", 
    ID == "84" ~ "Tu et al, 2023", 
    ID == "85" ~ "Zhou et al, 2023", 
    ID == "86" ~ "Zhang et al, 2023", 
    ID == "87" ~ "Lee et al, 2023", 
    ID == "88" ~ "Wu et al, 2024",  
    ID == "98" ~ "Zhu et al, 2023", 
    ID == "99" ~ "Pu et al, 2023", 
    ID == "102" ~ "Kim et al, 2024", 
    ID == "104" ~ "Wu et al, 2024", 
    ID == "105" ~ "Zheng et al, 2024", 
    ID == "106" ~ "Ota et al, 2024",  
    ID == "107" ~ "Yin et al, 2023", 
    ID == "109" ~ "Wu et al, 2024", 
    ID == "110" ~ "Hong et al, 2024", 
    ID == "111" ~ "Ozsahin et al, 2024", 
    ID == "112" ~ "Tomizawa et al, 2024", 
    ID == "113" ~ "Jin et al, 2024", 
    ID == "114" ~ "Tuerxun et al, 2024", 
    ID == "117" ~ "Hong et al, 2024", 
    ID == "118" ~ "Kim et al, 2024",     
    ID == "120" ~ "Tu et al, 2024", 
    ID == "122" ~ "Xie et al, 2024", 
    ID == "123" ~ "Hsu et al, 2024", 
    ID == "124" ~ "Xie et al, 2024", 
    ID == "126" ~ "Li et al, 2024", 
    ID == "127" ~ "Xiong et al, 2024", 
    ID == "128" ~ "Clark et al, 2024", 
    ID == "129" ~ "Mo et al, 2024", 
    ID == "130" ~ "Abdolizadeh et al, 2024", 
    ID == "132" ~ "Margoni et al, 2024",
    TRUE ~ ID  # Retain the original ID if no study label is specified
  ))


# Create dataset for study-level descriptive analyses.
# Retain one row per selected study observation by excluding additional 
# participant-group and B-value rows.
data_study_level <- data_clean %>%
  filter(
    Filter_subject == "No", 
    Filter_Bvalue == "No"
  )


# Create dataset with the primary B-value per study.
# Exclude additional observations representing alternative B-values.
data_primary_bvalue <- data_clean %>%
  filter(Filter_Bvalue == "No")


# Reshape ALPS measurements to long format.
data_long <- data_primary_bvalue %>%
  pivot_longer(
    cols = c(
      ALPS_R, ALPS_L, ALPS_A,
      SD_R, SD_L, SD_A,
      IQR25_R, IQR25_L, IQR25_A,
      IQR75_R, IQR75_L, IQR75_A
    ),
    names_to = c("measurement", "ALPS_side"),
    names_sep = "_",
    values_to = "value"
  ) %>%
  mutate(
    ALPS_side = dplyr::recode(
      ALPS_side,
      "L" = "left",
      "R" = "right",
      "A" = "average"
    )
  ) %>%
  pivot_wider(
    names_from = measurement,
    values_from = value
  )
