# ============================================================
# MICROALGAE RESEARCH PROJECT
# Script 05: Statistical Analysis
# Purpose: Evaluate differences in microalgal growth
# across brewery effluent concentrations.
# ============================================================
# STEP 1: Prepare the experimental data

library(dplyr)

microalgae_data <- microalgae_data %>%
  mutate(
    Species = factor(Species),
    Effluent_concentration_percent =
      factor(Effluent_concentration_percent),
    Day = factor(Day),
    Replicate = factor(Replicate),
    Bottle_ID = interaction(
      Species,
      Effluent_concentration_percent,
      Replicate,
      drop = TRUE
    )
  )

# Count unique experimental bottles
n_distinct(microalgae_data$Bottle_ID)
# STEP 2: Check measurements per bottle

microalgae_data %>%
  group_by(Bottle_ID) %>%
  summarise(
    Number_of_measurements = n(),
    .groups = "drop"
  ) %>%
  count(Number_of_measurements)

# STEP 3: Check the number of bottles per species and concentration

microalgae_data %>%
  distinct(Species, Effluent_concentration_percent, Replicate, Bottle_ID) %>%
  count(Species, Effluent_concentration_percent)
# STEP 4: Fit the repeated-measures mixed-effects model

growth_model <- lmer(
  Optical_density_750nm ~ Species * Effluent_concentration_percent * Day +
    (1 | Bottle_ID),
  data = microalgae_data
)

summary(growth_model)
# STEP 5: Test the overall effects of the model

anova(growth_model)
# ANOVA interpretation:
# Species, effluent concentration, and measurement day
# had statistically significant effects on optical density.
#
# All two-way interactions and the three-way interaction
# were also statistically significant (p < 0.05).
#
# The significant three-way interaction indicates that
# growth responses across concentration and time differed
# between the two microalgal species.
# STEP 6: Check model assumptions

# Residuals versus fitted values
plot(growth_model)

# Normal Q-Q plot
qqnorm(residuals(growth_model))
qqline(residuals(growth_model))
# Diagnostic interpretation:
# Residuals are approximately normally distributed,
# with some deviations at the tails.

# STEP 7: Save the mixed-effects model results

model_results <- capture.output(summary(growth_model))

writeLines(
  model_results,
  "Outputs/mixed_effects_model_summary.txt"
)
# STEP 8: Compare effluent concentrations within each species and day

library(emmeans)
# Calculate estimated mean growth for each species,
# effluent concentration, and measurement day

growth_emmeans <- emmeans(
  growth_model,
  ~ Effluent_concentration_percent | Species * Day
)
# Save estimated mean growth values
growth_emmeans_results <- as.data.frame(growth_emmeans)

write.csv(
  growth_emmeans_results,
  "Outputs/estimated_mean_growth_v2.csv",
  row.names = FALSE
)
# STEP 9: Compare effluent concentrations using Tukey adjustment

growth_comparisons <- pairs(
  growth_emmeans,
  adjust = "tukey"
)

# Display the comparisons
print(growth_comparisons)
# Save pairwise comparison results
growth_comparisons_results <- as.data.frame(growth_comparisons)

write.csv(
  growth_comparisons_results,
  "Outputs/pairwise_comparisons_v2.csv",
  row.names = FALSE
)
# STEP 10: Visualise estimated mean growth

library(ggplot2)

growth_plot <- ggplot(
  growth_emmeans_results,
  aes(
    x = Day,
    y = emmean,
    colour = factor(Effluent_concentration_percent),
    group = interaction(Species, Effluent_concentration_percent)
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_errorbar(
    aes(ymin = lower.CL, ymax = upper.CL),
    width = 0.3
  ) +
  facet_wrap(~ Species) +
  labs(
    title = "Estimated Growth Response of Microalgae to Brewery Effluent",
    x = "Measurement Day",
    y = "Estimated Optical Density at 750 nm",
    colour = "Effluent (%)"
  ) +
  theme_minimal()

print(growth_plot)
ggsave(
  "Outputs/estimated_growth_response_v2.png",
  plot = growth_plot,
  width = 12,
  height = 7,
  dpi = 300
)
# Save ANOVA results

anova_results <- as.data.frame(anova(growth_model))

anova_results$Effect <- rownames(anova_results)

rownames(anova_results) <- NULL

write.csv(
  anova_results,
  "Outputs/ANOVA_results.csv",
  row.names = FALSE
)
