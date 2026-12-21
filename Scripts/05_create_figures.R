# =============================================================================
# Title: Diffusion Tensor Imaging Along Perivascular Spaces (DTI-ALPS): What 
# could it mean?
# Subtitle: Create figures
# =============================================================================


# Load analysis results -------------------------------------------------------
source("Scripts/02_meta_analysis.R")
source("Scripts/03_diffusivity_analysis.R")
source("Scripts/04_publication_bias_analysis.R")


# Figure 3. Mean ALPS-index in patients per category --------------------------

# Prepare study labels and additional information columns.
k_Pt <- nrow(data_meta_Pt)

slabs_Pt <- paste0(
  data_meta_Pt$Study_name, 
  "_", 
  substr(data_meta_Pt$ALPS_side, 1, 1)
)

ilab_Pt  <- cbind(
  data_meta_Pt$Category, 
  data_meta_Pt$Number, 
  data_meta_Pt$Age
)

colnames(ilab_Pt) <- c(
  "Category", 
  "Patients (n)", 
  "Age (y)"
)


# Create forest plot.
# The figure can be saved using any graphics device (e.g. pdf(), png(), tiff()).
forest(
  x = model_meta_Pt, 
  slab = slabs_Pt, 
  order = seq_len(k_Pt),
  ilab = ilab_Pt, 
  ilab.lab = colnames(ilab_Pt),
  ilab.xpos = c(-0.9, -0.5, -0.1), 
  ilab.pos = 4,
  annotate = TRUE, 
  pch = 16, 
  refline = NA,
  header = "Study per disease category", 
  mlab = "Random-effects model"
)


# Add a vertical line at the pooled mean ALPS-index.
segments(
  coef(model_meta_Pt), 
  0, 
  coef(model_meta_Pt), 
  k_Pt, 
  col = "black", 
  lty = "33", 
  lwd = 0.8
)


# Figure 4. Mean ALPS-index in healthy subjects -------------------------------

# Prepare study labels and additional information columns.
k_HC <- nrow(data_meta_HC)

slabs_HC <- paste0(
  data_meta_HC$Study_name, 
  "_", 
  substr(data_meta_HC$ALPS_side, 1, 1)
)

ilab_HC <- data_meta_HC$Age


# Create forest plot.
# The figure can be saved using any graphics device (e.g. pdf(), png(), tiff()).
forest(
  x = model_meta_HC, 
  slab = slabs_HC, 
  order = seq_len(k_HC),
  annotate = TRUE, 
  pch = 16, 
  refline = NA,
  ilab = ilab_HC,
  ilab.xpos = -0.3,
  ilab.pos = 4
)


# Add the column heading for Age.
text(
  -0.3, 
  k_HC + 1.5, 
  "Age", 
  pos = 4, 
  font = 2
)


# Add a vertical line at the pooled mean ALPS-index.
segments(
  coef(model_meta_HC), 
  0, 
  coef(model_meta_HC), 
  k_HC, 
  col = "black", 
  lty = "33", 
  lwd = 0.8
)


# Figure 5. Estimated mean difference between patients and controls -----------

# Prepare study labels and additional information columns.
k_difference <- nrow(effect_size_difference)

slabs_difference <- paste0(
  effect_size_difference$Study_name, 
  "_", 
  substr(effect_size_difference$ALPS_side, 1, 1)
)

ilab_difference <- cbind(
  effect_size_difference$Category,
  effect_size_difference$Number_Healthy_subject,
  effect_size_difference$Number_Patients
)


# Create forest plot.
# The figure can be saved using any graphics device (e.g. pdf(), png(), tiff()).
forest(
  x = model_meta_difference,
  slab    = slabs_difference,
  order   = seq_len(k_difference),
  ilab    = ilab_difference,
  ilab.lab= c("Category", "N Ctrl", "N Pat"),
  ilab.xpos = c(-1.6, -1.3, -1.1),
  annotate = TRUE,
  pch      = 16,
  refline  = 0,
  header   = "Study (side)",
  mlab     = "Random-effects model"
)


# Figure 6. Study-level differences between patients and controls -------------

# Reshape study-level differences to long format.
data_figure6 <- data_diffusivity_differences %>%
  select(
    ID, 
    delta_ALPS_mean, 
    delta_numerator, 
    delta_denominator
  ) %>%
  pivot_longer(
    cols = starts_with("delta"),
    names_to = "measure",
    values_to = "difference"
  ) %>%
  mutate(
    measure = factor(
      measure, 
      levels = c(
        "delta_numerator", 
        "delta_denominator", 
        "delta_ALPS_mean"
      )
    )
  )


# Create dot plot for numerator and denominator differences.
plot_diffusivity_differences <- data_figure6 %>%
  filter(
    measure %in% c(
      "delta_numerator", 
      "delta_denominator"
    )
  ) %>%
  ggplot(
    aes(
      x = measure, 
      y = difference, 
      colour = measure
    )
  ) +
  geom_hline(
    yintercept = 0, 
    linewidth = 0.75, 
    colour = "#aaaaaa"
  ) +
  geom_quasirandom(
    width = 0.20, 
    size = 2
  ) +
  scale_y_continuous(
    limits = c(-2, 6), 
    breaks = seq(-2, 6, by = 1)
  ) +
  scale_colour_manual(
    values = c(
      "delta_numerator" = "#f4a261",
      "delta_denominator" = "#81c3d7"
    )
  ) +
  labs(
    x = NULL, 
    y = "Patients minus healthy controls") +
  theme_minimal(base_size = 12) +
  theme(
    panel.border = element_rect(
      colour = "black", 
      fill = NA, 
      linewidth = 0.5
    )
  )


# Create dot plot for ALPS-index differences.
plot_ALPS_differences <- data_figure6 %>%
  filter(measure == "delta_ALPS_mean") %>%
  ggplot(
    aes(
      x = measure, 
      y = difference, 
      colour = measure
    )
  ) +
  geom_hline(
    yintercept = 0, 
    linewidth = 0.75, 
    colour = "#aaaaaa"
  ) +
  scale_colour_manual(
    values = c(
      "delta_ALPS_mean" = "#9da1c9"
    )
  ) +
  geom_quasirandom(
    width = 0.20, 
    size = 2
  ) +
  scale_y_continuous(
    limits = c(-0.5, 1.5), 
    breaks = seq(-0.5, 1.5, by = 0.25)
  ) +
  labs(
    x = NULL, 
    y = NULL
  ) +
  theme_minimal(base_size = 12) + 
  theme(
    panel.border = element_rect(
      colour = "black", 
      fill = NA, 
      linewidth = 0.5
    )
  )


# Combine and display plots.
figure6 <- plot_diffusivity_differences + 
  plot_ALPS_differences + 
  plot_layout(widths = c(2, 1))

print(figure6)


# Figure 7. Weighted distribution of P-values ---------------------------------

figure7 <- ggplot(
  data_pvalues_weighted,
  aes(
    x = pvalue, 
    weight = weight
  )
) +
  geom_vline(
    xintercept = 0.05,
    colour = "#2F6690",
    linetype = "22",
    linewidth = 0.8
  ) +
  geom_histogram(
    bins = 50,
    fill = "#81C3D7",
    colour = "#2F6690",
    linewidth = 0.25,
    alpha = 0.85
  ) +
  scale_x_log10(
    breaks = c(
      1e-7, 
      1e-6, 
      1e-5, 
      1e-4, 
      1e-3, 
      1e-2, 
      1e-1, 
      1
    ),
    labels = c(
      "0.0000001",
      "0.000001",
      "0.00001",
      "0.0001",
      "0.001",
      "0.01",
      "0.1",
      "1"
    ),
    expand = expansion(
      mult = c(0.01, 0.02)
    )
  ) +
  coord_cartesian(
    xlim = c(1e-7, 1)
  ) +
  scale_y_continuous(
    breaks = seq(0, 40, by = 10),
    expand = expansion(
      mult = c(0, 0.05)
    )
  ) +
  labs(
    x = "P-values",
    y = "Weighted study count"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(colour = "lightgrey", linewidth = 0.5),
    panel.grid.minor.y = element_line(colour = "lightgrey", linewidth = 0.4),
    
    axis.title.x = element_text(size = 18, margin = margin(t = 15)),
    axis.title.y = element_text(size = 18, margin = margin(r = 15)),
    axis.text.x = element_text(colour = "black", size = 14),
    axis.text.y = element_text(colour = "black", size = 14),
    
    axis.line.x = element_line(colour = "black", linewidth = 0.4),
    axis.line.y = element_line(colour = "black", linewidth = 0.4),
    axis.ticks = element_line(colour = "black", linewidth = 0.4),
    
    plot.margin = margin(10, 10, 10, 10)
  )

print(figure7)


# Supplementary Figure 1. Number of cohorts per continent ---------------------

# Prepare data for plotting.
data_suppl_figure1 <- data_primary_bvalue


# Include missing cohort locations as a separate category.
data_suppl_figure1$Geo_cohort <- as.character(
  data_suppl_figure1$Geo_cohort
)

data_suppl_figure1$Geo_cohort[
  is.na(data_suppl_figure1$Geo_cohort)
  ] <- "Unknown"    


# Set the order of continents in the figure.
data_suppl_figure1$Geo_cohort <- factor(
  data_suppl_figure1$Geo_cohort, 
  levels = c(
    "Africa", 
    "Asia", 
    "Europe", 
    "North America", 
    "South America", 
    "Oceania", 
    "Unknown"
  )
)


# Add labels for the legend.
data_suppl_figure1$Subject_label <- ifelse(
  data_suppl_figure1$Subject == "Healthy subject", 
  "Healthy subjects", 
  "Patients"
)


# Create bar plot.
suppl_figure1 <- ggplot(
  data_suppl_figure1, 
  aes(
    x = Geo_cohort, 
    fill = Subject_label
  )
) +
  geom_bar(
    position = "dodge", 
    color = "black", 
    linewidth = 1.0, 
    alpha = 0.7, 
    width = 0.9
  ) +
  scale_fill_manual(
    values = c(
      "Patients" = "#2F6690", 
      "Healthy subjects" = "#81C3D7"
    )
  ) +
  labs(
    x = "Continent", 
    y = "Number of Cohorts"
  ) +
  theme_minimal(base_family = "Calibri") +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    
    panel.grid.major.y = element_line(color = "lightgrey", size = 0.5),
    panel.grid.minor.y = element_line(color = "lightgrey", size = 0.5),
    
    axis.title.x = element_text(size = 30, margin = margin(t = 20)),
    axis.title.y = element_text(size = 30, margin = margin(r = 20)),
    
    axis.text.x = element_text(color = "black", size = 30, angle = 45, hjust = 1),
    axis.text.y = element_text(color = "black", size = 30),
    
    legend.text = element_text(size = 26),
    legend.title = element_blank(),
    legend.key.size = unit(1.5, "cm")
  )

print(suppl_figure1)


# Supplementary Figure 2. Left-right differences in ALPS-index ----------------

# Prepare study labels and additional information columns.
k_LR <- nrow(data_meta_LR)
slabs_LR <- data_meta_LR$Study_name


# Create forest plot.
forest(
  x        = model_meta_LR,
  slab     = slabs_LR,
  order    = seq_len(k_LR),   
  annotate = TRUE,
  pch      = 16,
  refline  = 0,
  header   = "Study",
  mlab     = "Random‐effects model"
)


# Supplementary Figure 3. Number of articles published over time --------------

# Prepare data for plotting
data_suppl_figure3 <- data_study_level


# Convert publication dates imported from SPSS 
data_suppl_figure3$Date <- as.Date(
  as.POSIXct(
    data_suppl_figure3$Date,
    origin = "1582-10-14",
    tz = "GMT"
  )
)


# Define six-month intervals.
halfyear_breaks <- seq(
  from = as.Date("2017-01-01"),
  to = as.Date("2025-12-31"),
  by = "6 months"
)


# Create labels for each interval.
label_names <- format(halfyear_breaks[-length(halfyear_breaks)], "%Y")
label_half <- ifelse(format(halfyear_breaks[-length(halfyear_breaks)], "%m") == "01", "H1", "H2")
halfyear_labels <- paste(label_names, label_half, sep = "-")


# Assign each publication to a interval.
data_suppl_figure3$HalfYearLabel <- cut(
  data_suppl_figure3$Date,
  breaks = halfyear_breaks,
  labels = halfyear_labels,
  right = FALSE
)


# Retain chronological order of the intervals.
data_suppl_figure3$HalfYearLabel <- factor(
  data_suppl_figure3$HalfYearLabel, 
  levels = halfyear_labels
)


# Create bar plot.
suppl_figure3 <- ggplot(
  data_suppl_figure3, 
  aes(x = HalfYearLabel)
) +  
  geom_bar(
    fill = "#81C3D7", 
    color = "black", 
    linewidth = 1.0, 
    alpha = 0.7, 
    width = 0.9
  ) +
  labs(
    x = "Half-year period", 
    y = "Number of publications"
  ) +
  theme_minimal(base_family = "Calibri") +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "lightgrey", size = 0.5),
    panel.grid.minor.y = element_line(color = "lightgrey", size = 0.5),
    axis.title.x = element_text(size = 30, margin = margin(t = 20)),
    axis.title.y = element_text(size = 30, margin = margin(r = 20)),
    axis.text.x = element_text(color = "black", size = 20, angle = 45, hjust = 1),
    axis.text.y = element_text(color = "black", size = 30)
  )

print(suppl_figure3)
