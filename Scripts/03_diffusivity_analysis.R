# =============================================================================
# Title: Diffusion Tensor Imaging Along Perivascular Spaces (DTI-ALPS): What 
# could it mean?
# Subtitle: Diffusivity analysis
# =============================================================================


# Load prepared data ----------------------------------------------------------
source("Scripts/02_meta_analysis.R")


# Prepare diffusivity data ----------------------------------------------------

# Select studies with available diffusivity measurements.
data_diffusivity <- data_long %>%
  filter(
    !is.na(D_unit), 
    !is.na(Dxxproj)
  )


# Convert Dxxproj values reported as medians and IQRs to estimated means and SDs.
data_diffusivity <- data_diffusivity %>%
  mutate(
    Dxxproj_mean = case_when(
      D_unit == "Median" ~ (IQR25_Dxxproj + Dxxproj + IQR75_Dxxproj) / 3,
      D_unit == "Mean" ~ Dxxproj,
      TRUE ~ NA_real_
    ),
    
    SD_Dxxproj_mean = case_when(
      D_unit == "Median" ~ (IQR75_Dxxproj - IQR25_Dxxproj) / 1.35,
      D_unit == "Mean" ~ SD_Dxxproj,
      TRUE ~ NA_real_
    ),
    
    SE_Dxxproj = case_when(
      !is.na(SD_Dxxproj_mean) & !is.na(Number) ~ SD_Dxxproj_mean / sqrt(Number),
      TRUE ~ NA_real_
    )
  ) 


# Convert Dxxassoc values reported as medians and IQRs to estimated means and SDs.
data_diffusivity <- data_diffusivity %>%
  mutate(
    Dxxassoc_mean = case_when(
      D_unit == "Median" ~ (IQR25_Dxxassoc + Dxxassoc + IQR75_Dxxassoc) / 3,
      D_unit == "Mean" ~ Dxxassoc,
      TRUE ~ NA_real_
    ),
    
    SD_Dxxassoc_mean = case_when(
      D_unit == "Median" ~ (IQR75_Dxxassoc - IQR25_Dxxassoc) / 1.35,
      D_unit == "Mean" ~ SD_Dxxassoc,
      TRUE ~ NA_real_
    ),
    
    SE_Dxxassoc = case_when(
      !is.na(SD_Dxxassoc_mean) & !is.na(Number) ~ SD_Dxxassoc_mean / sqrt(Number),
      TRUE ~ NA_real_
    )
  ) 


# Convert Dyyproj values reported as medians and IQRs to estimated means and SDs.
data_diffusivity <- data_diffusivity %>%
  mutate(
    Dyyproj_mean = case_when(
      D_unit == "Median" ~ (IQR25_Dyyproj + Dyyproj + IQR75_Dyyproj) / 3,
      D_unit == "Mean" ~ Dyyproj,
      TRUE  ~ NA_real_
    ),
    
    SD_Dyyproj_mean = case_when(
      D_unit == "Median" ~ (IQR75_Dyyproj - IQR25_Dyyproj) / 1.35,
      D_unit == "Mean"   ~ SD_Dyyproj,
      TRUE ~ NA_real_
    ),
    
    SE_Dyyproj = case_when(
      !is.na(SD_Dyyproj_mean) & !is.na(Number) ~ SD_Dyyproj_mean / sqrt(Number),
      TRUE ~ NA_real_
    )
  ) 


# Convert Dzzassoc values reported as medians and IQRs to estimated means and SDs.
data_diffusivity <- data_diffusivity %>%
  mutate(
    Dzzassoc_mean = case_when(
      D_unit == "Median" ~ (IQR25_Dzzassoc + Dzzassoc + IQR75_Dzzassoc) / 3,
      D_unit == "Mean" ~ Dzzassoc,
      TRUE ~ NA_real_
    ),
    
    SD_Dzzassoc_mean = case_when(
      D_unit == "Median" ~ (IQR75_Dzzassoc - IQR25_Dzzassoc) / 1.35,
      D_unit == "Mean" ~ SD_Dzzassoc,
      TRUE ~ NA_real_
    ),
    
    SE_Dzzassoc = case_when(
      !is.na(SD_Dzzassoc_mean) & !is.na(Number) ~ SD_Dzzassoc_mean / sqrt(Number),
      TRUE  ~ NA_real_
    )
  ) 


# Retain diffusivity and ALPS measurements from the same hemisphere. 
data_diffusivity <- data_diffusivity %>%
  filter(D_side == ALPS_side)


# Calculate numerator and denominator -----------------------------------------

data_diffusivity <- data_diffusivity %>%
  rowwise() %>%
  mutate( 
    numerator = (Dxxproj_mean + Dxxassoc_mean) / 2,
    denominator = (Dyyproj_mean + Dzzassoc_mean) / 2
  ) %>%
  ungroup()


# Adjust labels
data_diffusivity <- data_diffusivity %>%
  mutate(
    Subject = dplyr::recode(
      Subject,
      `Healthy subject` = "Healthy_subject",
      Patients = "Patients"
    )
  )


# Prepare paired patient-control data -----------------------------------------

data_diffusivity_paired <- data_diffusivity %>%
  dplyr::select(
    ID, 
    Number, 
    Subject, 
    ALPS_mean, 
    numerator, 
    denominator
  ) %>%
  pivot_wider(
    names_from   = Subject,
    values_from  = c(
      ALPS_mean, 
      Number, 
      numerator, 
      denominator
    ),
    names_glue = "{.value}_{Subject}"
  )


# Paired Wilcoxon tests -------------------------------------------------------

wilcox.test(
  data_diffusivity_paired$ALPS_mean_Patients, 
  data_diffusivity_paired$ALPS_mean_Healthy_subject, 
  paired = TRUE
)


wilcox.test(
  data_diffusivity_paired$denominator_Patients, 
  data_diffusivity_paired$denominator_Healthy_subject, 
  paired = TRUE
)


wilcox.test(
  data_diffusivity_paired$numerator_Patients, 
  data_diffusivity_paired$numerator_Healthy_subject, 
  paired = TRUE
)


# Diffusivity differences between patients and healthy subjects ---------------

data_diffusivity_differences <- data_diffusivity_paired %>%
  mutate(
    delta_ALPS_mean = ALPS_mean_Patients - ALPS_mean_Healthy_subject,
    
    delta_numerator = (numerator_Patients - numerator_Healthy_subject) * 1e4,
    
    delta_denominator = (denominator_Patients - denominator_Healthy_subject) * 1e4
  )

summary(data_diffusivity_differences$delta_ALPS_mean)
summary(data_diffusivity_differences$delta_numerator)
summary(data_diffusivity_differences$delta_denominator)
