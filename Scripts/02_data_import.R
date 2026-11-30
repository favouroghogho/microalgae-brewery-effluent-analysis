# ==================================================
# MICROALGAE RESEARCH PROJECT
# Script 02: Data Import
# Purpose: Import the cleaned experimental dataset
# ==================================================

# Install and load the package for reading Excel files
install.packages("readxl")
library(readxl)
# Import the cleaned experimental dataset
microalgae_data <- read_excel(
  "Cleaned_Data/Microalgae_Cleaned_Dataset.xlsx"
)
# View the imported dataset
View
# Check the structure of the dataset
str(microalgae_data)
# Check for missing values in the dataset
colSums(is.na(microalgae_data))
# Count observations for each species and concentration
table(
  microalgae_data$Species,
  microalgae_data$Effluent_concentration_percent
)
