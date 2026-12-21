# =============================================================================
# Title: Diffusion Tensor Imaging Along Perivascular Spaces (DTI-ALPS): What 
# could it mean?
# Subtitle: Meta-analysis
# =============================================================================


# Load prepared data ----------------------------------------------------------
source("Scripts/00_setup_data_preparation.R")


# Prepare data for meta-analysis ----------------------------------------------

# Convert publication dates imported from SPSS.
data_long$Date <- as.POSIXct(
  data_long$Date, 
  origin = "1582-10-14", 
  tz = "GMT")


# Convert medians and interquartile ranges (IQR) to estimated means and
# standard deviations (SD) using the method described by Wan et al. (2014). 
# Standard errors (SE) are subsequently calculated from the SD and sample size.
data_long <- data_long %>%
  mutate(
    is_median = is.na(SD) & !is.na(IQR25) & !is.na(IQR75),
    
    ALPS_mean = case_when(
      is_median ~ (IQR25 + ALPS + IQR75) / 3,
      TRUE ~ ALPS
    ),
    
    SD_mean = case_when(
      is_median ~ (IQR75 - IQR25) / 1.35,
      TRUE ~ SD
    ),

    SE = ifelse(
      !is.na(SD_mean) & !is.na(Number),
      SD_mean / sqrt(Number), 
      NA_real_
      )
  ) 


# Meta-analysis of healthy subjects -------------------------------------------

# Select healthy subject cohorts eligible for meta-analysis.
data_meta_HC <- data_long %>%
  filter(
    Subject == "Healthy subject", 
    !is.na(ALPS_mean), 
    !is.na(SE)
  ) %>%
  arrange(
    Age, 
    ID, 
    factor(ALPS_side, 
           levels = c("left", "right", "average"))
  )


# Fit a random-effects meta-analysis model.
model_meta_HC <- rma(
  yi = ALPS_mean, 
  sei = SE, 
  data = data_meta_HC,
  method = "REML"
)


# Extract results reported in manuscript.
pooled_estimate_HC <- coef(model_meta_HC)
ci_lower_HC        <- model_meta_HC$ci.lb
ci_upper_HC        <- model_meta_HC$ci.ub

min_ALPS_HC <- min(
  data_meta_HC$ALPS_mean, 
  na.rm = TRUE
)

max_ALPS_HC <- max(
  data_meta_HC$ALPS_mean, 
  na.rm = TRUE
)

# Print results.
cat("Pooled mean DTI‑ALPS estimate in healthy subjects:", 
    round(pooled_estimate_HC, 3), 
    "\n"
)

cat("95% CI:", 
    round(ci_lower_HC, 3), 
    "to", 
    round(ci_upper_HC, 3), 
    "\n"
)

cat("Minimum individual estimated mean ALPS-index in healthy subjects:", 
    round(min_ALPS_HC, 3), 
    "\n"
)

cat("Maximum individual estimated mean ALPS-index in healthy subjects:", 
    round(max_ALPS_HC, 3), 
    "\n"
)


# Meta-analysis of patients ---------------------------------------------------

# Select patient cohorts eligible for meta-analysis.
data_meta_Pt <- data_long %>%
  filter(
    Subject == "Patients", 
    !is.na(ALPS_mean), 
    !is.na(SE)
  ) %>%
  arrange(Category, 
          ID, 
          factor(
            ALPS_side, 
            levels = c("left", "right", "average")
          )
  )

# Fit a random-effects meta-analysis model.
model_meta_Pt <- rma(
  yi = ALPS_mean, 
  sei = SE, 
  data = data_meta_Pt,
  method = "REML"
)


# Meta-analysis of patient-control differences --------------------------------

# Select studies that included both patients and healthy subjects.
data_meta_difference <- data_long %>%
  filter(
    Population %in% "Both",
    !is.na(ALPS_mean),
    !is.na(SD_mean),
    !is.na(Number)
  ) %>% 
  select(
    ID, 
    Study_name, 
    Date, 
    Category, 
    ALPS_side, 
    Subject, 
    ALPS_mean, 
    SD_mean, 
    Number
  ) %>%
  pivot_wider(
    names_from   = Subject,
    values_from  = c(ALPS_mean, SD_mean, Number),
    names_glue   = "{.value}_{Subject}"
  )


# Replace spaces in column names with underscores.
names(data_meta_difference) <- gsub(
  " ", 
  "_", 
  names(data_meta_difference)
)


# Calculate mean differences and corresponding sampling variances.
# With patients specified as group 1 and healthy subjects as group 2, negative 
# values indicate a lower ALPS-index in patients.
effect_size_difference <- escalc(
  measure  = "MD",
  m1i      = ALPS_mean_Patients,
  sd1i     = SD_mean_Patients,
  n1i      = Number_Patients,
  m2i      = ALPS_mean_Healthy_subject,
  sd2i     = SD_mean_Healthy_subject,
  n2i      = Number_Healthy_subject,
  data     = data_meta_difference,
  var.names= c("yi", "vi")
) %>%
  filter(
    !is.na(yi), 
    !is.na(vi)
  ) %>%
  arrange(
    Category,
    Study_name,
    factor(
      ALPS_side, 
      levels = c("left", "right", "average")
    )
  )


# Fit a random-effects meta-analysis model.
model_meta_difference <- rma(
  yi, 
  vi, 
  data = effect_size_difference, 
  method = "REML"
)


# Meta-analysis of left-right differences -------------------------------------

# Select healthy control cohorts reporting both left and right ALPS-indices.
data_meta_LR <- data_long %>%
  filter(
    Subject == "Healthy subject",
    !is.na(ALPS_mean), 
    !is.na(SE)
  ) %>% 
  arrange(
    Date, 
    ID, 
    factor(
      ALPS_side, 
      levels = c("left", "right", "average")
    )
  ) %>%
  group_by(ID) %>%
  filter(all(c("left", "right") %in% ALPS_side)) %>%
  ungroup() %>%
  select(
    Study_name, 
    ID, 
    ALPS_side, 
    ALPS_mean, 
    SE
  )


# Reshape left and right ALPS measurements to wide format.
data_meta_LR <- data_meta_LR %>%
  pivot_wider(
    names_from = ALPS_side, 
    values_from = c(ALPS_mean, SE),
    names_glue = "{.value}_{ALPS_side}"
  )


# Calculate right minus left differences and corresponding standard errors.
data_meta_LR <- data_meta_LR %>%
  mutate(
    yi = ALPS_mean_right - ALPS_mean_left,
    sei = sqrt(SE_right^2 + SE_left^2)
  )


# Fit a random-effects meta-analysis model.
model_meta_LR <- rma(
  yi = yi, 
  sei = sei,
  data = data_meta_LR,
  method = "REML"
)
