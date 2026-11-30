# 1. Load required packages

library(readxl)
library(tidyverse)
library(janitor)
library(writexl)
# 2. Check loaded packages

packageVersion("readxl")
packageVersion("tidyverse")
packageVersion("janitor")
packageVersion("writexl")

 # 3. Set working directory
getwd()

setwd("C:/Users/DELL/OneDrive/WhatsApp Video/Microalgae_Research_R")
getwd()
# 4. Set the new local working directory
setwd("C:/Users/DELL/Microalgae_Research_R_Local")
getwd()
# 5. Locate Excel data files

# 6. Import the complete experimental dataset

experimental_data <- read_excel(
  "Raw_Data/01_Complete_Experimental_Data.xlsx", 
  skip = 2
)

# 7. Inspect the imported data

View(experimental_data)

dim(experimental_data)

names(experimental_data)
# 8. Examine the structure of the experimental dataset

glimpse(experimental_data)
# 9. Inspect all column names individually

data.frame(
  Column_Number = seq_along(names(experimental_data)),
  Column_Name = names(experimental_data)
)
list.files("Raw_Data", pattern = "\\.xlsx$", full.names = TRUE)
# 10. Check the data types of all columns

sapply(experimental_data, class)
# 11. Inspect the first experimental data block

head(experimental_data[, 1:10], 15)
# 12. Check the structure of the imported dataset

str(experimental_data)
# 13. Examine the first 10 rows of the dataset

print(experimental_data[1:10, 1:5])
# 14. Inspect columns 11 to 23

print(experimental_data[1:10, 11:23])
# 15. Examine the second experimental data block

print(experimental_data[1:20, 14:23])
# 16. Examine the first experimental data block

print(experimental_data[1:20, 1:10])
# 17. Check missing values in each column

colSums(is.na(experimental_data))
# 18. Compare the structure of both experimental blocks

row_check <- data.frame(
  Row = 1:nrow(experimental_data),
  First_Concentration = experimental_data[[1]],
  First_Replicate = experimental_data[[2]],
  First_Day0 = experimental_data[[3]],
  Second_Concentration = experimental_data[[14]],
  Second_Replicate = experimental_data[[15]],
  Second_Day0 = experimental_data[[16]]
)

View(row_check)
# 19. Identify rows containing concentration values

first_block_rows <- data.frame(
  Row = 1:nrow(experimental_data),
  Concentration = experimental_data[[1]],
  Replicate = experimental_data[[2]]
)

second_block_rows <- data.frame(
  Row = 1:nrow(experimental_data),
  Concentration = experimental_data[[14]],
  Replicate = experimental_data[[15]]
)

# Display rows where concentrations are recorded

first_block_rows[
  !is.na(first_block_rows$Concentration), ]

second_block_rows[
  !is.na(second_block_rows$Concentration), ]
# 20. Inspect the transition between experimental blocks

experimental_data[30:38, c(1:3, 14:16)]
# 21. Inspect rows around the species transition

experimental_data[25:38, 1:23]
# 22. Compare both experimental blocks around the transition

transition_check <- data.frame(
  Excel_Row = 25:38,
  First_Concentration = experimental_data[[1]][25:38],
  First_Replicate = experimental_data[[2]][25:38],
  First_Day0 = experimental_data[[3]][25:38],
  Second_Concentration = experimental_data[[14]][25:38],
  Second_Replicate = experimental_data[[15]][25:38],
  Second_Day0 = experimental_data[[16]][25:38]
)

print(transition_check, row.names = FALSE)
# 23. View the transition comparison table

View(transition_check)
# 24. Display all columns in the transition table

View(transition_check)
# 25. Inspect the original dataset around the transition

View(experimental_data[25:38, 1:23])
# 26. Inspect the second experimental block

View(experimental_data[25:38, 14:23])
# 27. Inspect all recorded concentrations in the second block

View(second_block_rows)
# 28. Identify all recorded concentrations in the second block

second_block_rows[
  !is.na(second_block_rows$Concentration),
]
# 29. Examine the species transition and both concentration blocks

print(
  experimental_data[1:38, c(1:3, 14:16)]
)
# 30. Examine the species transition in detail

print(
  experimental_data[25:38, c(1:3, 14:16)],
  n = Inf,
  width = Inf
)
# 31. Inspect species labels in the original dataset

print(experimental_data[1:38, 1])
# 32. Display all entries in the first column

print(
  experimental_data[1:38, 1],
  n = Inf,
  width = Inf
)
# 33. Inspect the first 30 rows of the first column

print(
  experimental_data[1:30, 1],
  n = Inf
)
# 34. Search for both species names in the dataset

data_matrix <- as.matrix(experimental_data)

which(
  grepl("MONORAPHIDIUM", data_matrix, ignore.case = TRUE),
  arr.ind = TRUE
)

which(
  grepl("DIMORPHOCOCCUS", data_matrix, ignore.case = TRUE),
  arr.ind = TRUE
)
# 35. Locate species names by exact row and column

mono_matches <- which(
  matrix(
    grepl("MONORAPHIDIUM", data_matrix, ignore.case = TRUE),
    nrow = nrow(data_matrix)
  ),
  arr.ind = TRUE
)

dimorpho_matches <- which(
  matrix(
    grepl("DIMORPHOCOCCUS", data_matrix, ignore.case = TRUE),
    nrow = nrow(data_matrix)
  ),
  arr.ind = TRUE
)

print(mono_matches)
print(dimorpho_matches)
# 36. Search for alternative spellings of the first species

mono_search <- which(
  matrix(
    grepl("MONO|RAPH|CONTORT",
          data_matrix,
          ignore.case = TRUE),
    nrow = nrow(data_matrix)
  ),
  arr.ind = TRUE
)

print(mono_search)

# 37. Inspect the first column of the original dataset

print(experimental_data[1:38, 1])
# 38. Extract actual text labels, excluding numbers

all_values <- unique(trimws(as.character(data_matrix)))

text_entries <- all_values[
  !is.na(all_values) &
    all_values != "" &
    is.na(suppressWarnings(as.numeric(all_values)))
]

print(text_entries)
# 39. Inspect the first 24 rows and first 13 columns

print(
  experimental_data[1:24, 1:13],
  n = 24,
  width = Inf
)
# 40. Examine the first 13 rows in detail

print(
  experimental_data[1:13, 1:13],
  n = 13,
  width = Inf
)
# 41. Search the entire dataset for both species

text_matrix <- as.matrix(experimental_data)

# Preserve the original row and column structure
match_matrix <- matrix(
  grepl(
    "MONO|DIMORPHO",
    text_matrix,
    ignore.case = TRUE
  ),
  nrow = nrow(text_matrix),
  ncol = ncol(text_matrix)
)

# Locate matching cells
species_matches <- which(
  match_matrix,
  arr.ind = TRUE
)

print(species_matches)

# Display the actual text found
if (nrow(species_matches) > 0) {
  
  print(data.frame(
    Row = species_matches[, 1],
    Column = species_matches[, 2],
    Text = text_matrix[species_matches]
  ))
  
} else {
  print("No species names found.")
}
# 42. Search for each species separately

mono_search <- matrix(
  grepl("MONORAPHIDIUM", text_matrix, ignore.case = TRUE),
  nrow = nrow(text_matrix),
  ncol = ncol(text_matrix)
)

dimorpho_search <- matrix(
  grepl("DIMORPHOCOCCUS", text_matrix, ignore.case = TRUE),
  nrow = nrow(text_matrix),
  ncol = ncol(text_matrix)
)

# Locate each species
mono_hits <- which(mono_search, arr.ind = TRUE)

dimorpho_hits <- which(dimorpho_search, arr.ind = TRUE)

# Display results
print("MONORAPHIDIUM LOCATIONS")
print(mono_hits)

print("DIMORPHOCOCCUS LOCATIONS")
print(dimorpho_hits)
# 43. Search for alternative species labels

contortum_search <- which(
  grepl("CONTORTUM", text_matrix, ignore.case = TRUE),
  arr.ind = TRUE
)

mono_search_all <- which(
  grepl("MONO", text_matrix, ignore.case = TRUE),
  arr.ind = TRUE
)

print("CONTORTUM LOCATIONS")
print(contortum_search)

print("MONO LOCATIONS")
print(mono_search_all)
