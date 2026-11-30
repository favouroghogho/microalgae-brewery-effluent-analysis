# =========================================
# MICROALGAE RESEARCH PROJECT
# Script 04: Data Visualisation
# Purpose: Visualise microalgal growth over time
# =========================================
# Load packages for data visualisation
library(ggplot2)
library(dplyr)
# Calculate mean optical density for each experimental group

growth_summary <- microalgae_data %>%
  group_by(Species, Effluent_concentration_percent, Day) %>%
  summarise(
    Mean_OD = mean(Optical_density_750nm),
    SD = sd(Optical_density_750nm),
    SE = SD / sqrt(n()),
    .groups = "drop"
  )
View(growth_summary)
# Graph 1: Growth of Dimorphococcus lunatus

dimorphococcus_data <- growth_summary %>%
  filter(Species == "Dimorphococcus lunatus")
View(dimorphococcus_data)
# Plot growth of Dimorphococcus lunatus

ggplot(dimorphococcus_data,
       aes(x = Day,
           y = Mean_OD,
           colour = factor(Effluent_concentration_percent),
           group = Effluent_concentration_percent)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_errorbar(
    aes(ymin = Mean_OD - SE,
        ymax = Mean_OD + SE),
    width = 0.3
  ) +
  scale_colour_manual(values = c(
    "0" = "#000000",
    "5" = "#E41A1C",
    "10" = "#377EB8",
    "25" = "#4DAF4A",
    "50" = "#984EA3",
    "75" = "#FF7F00",
    "100" = "#A65628"
  ))+
  labs(
    title = "Growth of Dimorphococcus lunatus",
    x = "Measurement Day",
    y = "Mean Optical Density at 750 nm",
    colour = "Effluent Concentration (%)"
  ) +
  theme_minimal()
# Save Graph 1 with standard error bars

ggsave(
  "Figures/Figure_1_Dimorphococcus_Growth_Curve_SE.png",
  plot = last_plot(),
  width = 10,
  height = 7,
  dpi = 300
)
# Graph 2: Growth of Monoraphidium contortum
monoraphidium_data <- growth_summary %>%
  filter(Species == "Monoraphidium contortum")

View(monoraphidium_data)
ggplot(monoraphidium_data,
       aes(x = Day,
           y = Mean_OD,
           colour = factor(Effluent_concentration_percent),
           group = Effluent_concentration_percent)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_errorbar(
    aes(
      ymin = Mean_OD - SE,
      ymax = Mean_OD + SE
    ),
    width = 0.3
  ) +
  scale_colour_manual(values = c(
    "0" = "#000000",
    "5" = "#E41A1C",
    "10" = "#377EB8",
    "25" = "#4DAF4A",
    "50" = "#984EA3",
    "75" = "#FF7F00",
    "100" = "#A65628"
  )) +
  labs(
    title = "Growth of Monoraphidium contortum",
    x = "Measurement Day",
    y = "Mean Optical Density at 750 nm",
    colour = "Effluent Concentration (%)"
  ) +
  theme_minimal()
# Save Graph 1
ggsave(
  "Figures/Growth_Monoraphidium_contortum.png",
  plot = last_plot(),
  width = 10,
  height = 7,
  dpi = 300
)
# FIGURE 3: Combined comparison of both microalgal species
# Prepare the combined growth response plot

combined_growth_plot <- ggplot(
  growth_summary,
  aes(
    x = Day,
    y = Mean_OD,
    colour = factor(Effluent_concentration_percent),
    group = Effluent_concentration_percent
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_errorbar(
    aes(
      ymin = Mean_OD - SE,
      ymax = Mean_OD + SE
    ),
    width = 0.3
  ) +
  facet_wrap(~ Species, nrow = 1) +
  labs(
    title = "Growth Response of Two Microalgal Species to Brewery Effluent",
    x = "Measurement Day",
    y = "Mean Optical Density at 750 nm",
    colour = "Effluent Concentration (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    strip.text = element_text(size = 12, face = "italic"),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9)
  )
print(combined_growth_plot)
ggsave(
  "Outputs/combined_species_growth_response_v2.png",
  plot = combined_growth_plot,
  width = 14,
  height = 7,
  dpi = 300
)
