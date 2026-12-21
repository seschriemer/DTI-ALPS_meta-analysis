# =============================================================================
# Title: Diffusion Tensor Imaging Along Perivascular Spaces (DTI-ALPS): What 
# could it mean?
# Subtitle: Descriptive statistics
# =============================================================================


# Load prepared data ----------------------------------------------------------
source("Scripts/00_setup_data_preparation.R")


# Study and population characteristics -----------------------------------------

# Number of studies that included only patients, only healthy subjects or both.
data_study_level %>%
  count(Population) %>%
  mutate(percentage = n / sum(n) * 100)


# Number of studies with a retrospective study design.
data_study_level %>%
  count(study_design) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  arrange(desc(n))


# Healthy subjects.
data_HC <- data_primary_bvalue %>%
  filter(Subject == "Healthy subject")

total_n_HC <- sum(data_HC$Number, na.rm = TRUE)
total_female_HC <- sum(data_HC$Sex, na.rm = TRUE)
percentage_female_HC <- (total_female_HC / total_n_HC) * 100

cat("Total number of healthy subjects:", total_n_HC, "\n")
cat("Total number of female healthy subjects:", total_female_HC, "\n")
cat("Percentage of female healthy subjects:", round(percentage_female_HC, 1), "%\n")


# Patients.
data_Pt <- data_primary_bvalue %>%
  filter(Subject == "Patients")

total_n_Pt <- sum(data_Pt$Number, na.rm = TRUE)
total_female_Pt <- sum(data_Pt$Sex, na.rm = TRUE)
percentage_female_Pt <- (total_female_Pt / total_n_Pt) * 100

cat("Total number of patients:", total_n_Pt, "\n")
cat("Total number of female patients:", total_female_Pt, "\n")
cat("Percentage of female patients:", round(percentage_female_Pt, 1), "%\n")


# MRI acquisition characteristics ---------------------------------------------

# Use of susceptibility-weighted imaging.
data_study_level %>%
  count(SWI) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  arrange(desc(n))


# Distribution of B-values used across studies.
data_bvalue <- data_clean %>% 
  filter(Filter_subject == "No")

table(data_bvalue$Bvalue)

data_bvalue$Bvalue_factor <- factor(
  data_bvalue$Bvalue,
  levels = c(600, 800, 900, 1000, 1150, 1250, 2000),
  labels = c("600", "800", "900", "1000", "1150", "1250", "2000")
)

data_bvalue %>%
  count(Bvalue_factor) %>%
  mutate(percentage = n / sum(n) * 100) 


# DTI-ALPS measurement characteristics ----------------------------------------

# Distribution of ROI shape.
data_study_level %>%
  count(ROI_shape) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  arrange(desc(n))


# Distribution of ROI diameters.
data_study_level %>%
  count(ROI_size_categorical) %>%
  mutate(percentage = n / sum(n) * 100) %>% 
  arrange(desc(n))


# Manual versus atlas-based ROI placement.
data_study_level %>%
  count(ROI_atlas_manual) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  arrange(desc(n))


# Use of MNI for ROI placement.
data_study_level %>%
  count(MNI) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  arrange(desc(n))


# Number of studies in which DTI-ALPS values were extracted from figures.
data_study_level %>%
  count(ALPS_onlygraph) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  arrange(desc(n))


# Number of studies in which diffusivity values were extracted from figures.
data_study_level %>%
  count(D_onlygraph) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  arrange(desc(n))


# Geographic characteristics --------------------------------------------------

# Distribution of cohort location by participant group.
data_primary_bvalue %>%
  group_by(Subject, Geo_cohort) %>%
  summarise(count = n(), .groups = "drop") %>%
  arrange(Subject, desc(count))


# Number of missing cohort locations.
sum(is.na(data_primary_bvalue$Geo_cohort))


# Distribution of cohort locations at study level.
data_study_level %>%
  group_by(Geo_cohort) %>%
  summarise(count = n(), .groups = "drop") %>%
  arrange(desc(count))


# Summary output --------------------------------------------------------------

# Healthy subjects
HC_summary <- data_primary_bvalue %>% 
  filter(Subject == "Healthy subject") %>% 
  select(Number, Age, Sex, Handedness, SWI, ROI_size, ROI_shape) %>% 
  skim()

# Patients
Pt_summary <- data_primary_bvalue %>% 
  filter(Subject == "Patients") %>% 
  select(Number, Age, Sex, Handedness, SWI, ROI_size, ROI_shape) %>% 
  skim()

print(HC_summary)
print(Pt_summary)
