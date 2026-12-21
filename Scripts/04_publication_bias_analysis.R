# =============================================================================
# Title: Diffusion Tensor Imaging Along Perivascular Spaces (DTI-ALPS): What 
# could it mean?
# Subtitle: Publication bias analysis
# =============================================================================


# Load prepared data ----------------------------------------------------------
source("Scripts/00_setup_data_preparation.R")


# Prepare data ----------------------------------------------------------------

# Define P-value variables
pvalue_vars <- c(
  "pvalue_A", 
  "pvalue_B", 
  "pvalue_C", 
  "pvalue_D", 
  "pvalue_E"
)


# Prepare weighted P-value data
data_pvalues_weighted <- data_study_level %>%
  mutate(
    across(
      all_of(pvalue_vars), 
      as.numeric
    ),
    n_pvalues = rowSums(
      !is.na(across(all_of(pvalue_vars)))
    )
  ) %>%
  filter(n_pvalues > 0) %>%
  pivot_longer(
    cols = all_of(pvalue_vars),
    names_to = "pvalue_variable",
    values_to = "pvalue"
  ) %>%
  filter(!is.na(pvalue)) %>%
  mutate(
    weight = 1 / n_pvalues
  ) %>%
  filter(
    pvalue > 0, 
    pvalue <= 1
  )


# Summarize weighted P-value distribution -------------------------------------

publication_bias_summary <- data_pvalues_weighted %>%
  summarise(
    n_studies = n_distinct(ID),
    n_pvalues = n(),
    total_weight = sum(weight),
    weighted_p_below_0.05 = sum(weight[pvalue < 0.05]),
    percentage_weighted_p_below_0.05 = weighted_p_below_0.05 / total_weight * 100
  )

print(publication_bias_summary)
