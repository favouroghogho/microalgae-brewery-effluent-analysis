# ==================================================
# MICROALGAE RESEARCH PROJECT
# Script 03: Descriptive Statistics
# Purpose: Summarise optical density measurements
# ==================================================
# Load the cleaned dataset
library(readxl)

microalgae_data <- read_excel(
  "Cleaned_Data/Microalgae_Cleaned_Dataset.xlsx"
)
# Calculate mean, standard deviation and standard error
# for each species, concentration and measurement day
# Load package for data manipulation
install.packages("dplyr")
library(dplyr)
# Summarise optical density by experimental group
growth_summary <- microalgae_data %>%
  group_by(Species, Effluent_concentration_percent, Day) %>%
  summarise(
    Mean_OD = mean(Optical_density_750nm),
    SD = sd(Optical_density_750nm),
    SE = SD / sqrt(n()),
    .groups = "drop"
  )
# Check the number of replicates in each experimental group

replicate_check <- microalgae_data %>%
  group_by(Species, Effluent_concentration_percent, Day) %>%
  summarise(
    Number_of_replicates = n(),
    .groups = "drop"
  )

View(replicate_check)
# Export descriptive statistics

write.csv(
  growth_summary,
  "Outputs/growth_summary.csv",
  row.names = FALSE
)
