##############################################################################
# Title:
# Purpose: Download, explore, and analyze a NYC Open Data dataset in R
# Author:
# Created:
# Updated:
# Notes:
#
# R Version: 4.5.1 (2025-06-13)
# IDE: RStudio (Posit Cloud) or RStudio Desktop
##############################################################################

# Script Workflow:
#   1. Prepare a clean session
#   2. Load required packages
#   3. Set dataset information
#   4. Download the dataset
#   5. Preview the data
#   6. Inspect the data structure
#   7. Select relevant columns
#   8. See the entries in a column 
#   9. Display the entries in column
#  10. Cleaning the data
#  11. Remove duplicates
#  12. Transform data
#  13. Analyze data
#  14. 14: Save to file
#  15. Visualize number of trees by zip_city
#  16. Visualize tree species by zip_city

##############################################################################
# Step 1 - Prepare a clean R session
##############################################################################


if (requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  rstudioapi::executeCommand("consoleClear")
}

cat("=====================================\n")
cat("Step 1: Preparing a clean R session\n")
cat("=====================================\n")

rm(list = ls())

message("Workspace cleared. Starting clean.")

##############################################################################
# Step 2 - Load required packages
##############################################################################

cat("=====================================\n")
cat("Step 2: Loading required packages\n")
cat("=====================================\n")

required_packages <- c("dplyr", "readr", "ggplot2")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("Installing package: ", pkg)
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

message("Required packages loaded.")

##############################################################################
# Step 3 - Set dataset information
##############################################################################

cat("=====================================\n")
cat("Step 3: Setting dataset information\n")
cat("=====================================\n")

# Edit these values if you want to use a different NYC Open Data dataset
# dataset_name   = a short label you choose
# dataset_id     = the dataset code from the NYC Open Data page
# max_row_count  = smaller numbers download faster

dataset_name  <- "2015_Street_Tree_Census"
dataset_id    <- "nwxe-4ae8"
max_row_count <- 50000
domain        <- "https://data.cityofnewyork.us"

base_url     <- sprintf("%s/resource/%s.csv", domain, dataset_id)
lookup_url     <- sprintf("%s/resource/%s", domain, dataset_id)
download_url <- sprintf("%s?$limit=%s", base_url, max_row_count)

cat("Dataset Information:\n")
cat("=====================================\n")
cat("Name:       ", dataset_name, "\n")
cat("Dataset ID: ", dataset_id, "\n")
cat("Row limit:  ", max_row_count, "\n")
cat("Domain:     ", domain, "\n")
cat("URL:        ", download_url, "\n")
cat("Lookup URL: ", lookup_url, "\n")
cat("=====================================\n")

##############################################################################
# Step 4 - Download the dataset
##############################################################################

cat("=====================================\n")
cat("Step 4: Downloading the dataset\n")
cat("=====================================\n")
cat("This may take a few seconds depending on the dataset size.\n\n")

df <- tryCatch(
  read_csv(
    file = download_url,
    show_col_types = FALSE,
    progress = FALSE
  ),
  error = function(e) {
    stop(
      paste(
        "The dataset could not be downloaded.",
        "Check your internet connection and dataset ID.",
        "Original error:", e$message
      )
    )
  }
)

message("Dataset downloaded successfully into the data frame named df.")


##############################################################################
# Step 5 - Preview the data
##############################################################################

cat("=====================================\n")
cat("Step 5: Previewing the data\n")
cat("=====================================\n")

cat("Rows downloaded:   ", nrow(df), "\n", sep = "")
cat("Number of columns: ", ncol(df), "\n", sep = "")

message("The dataset is stored in the data frame named df.")

# cat("First 5 rows:\n")
# print(head(df, 5))

cat("\nColumn names in ", dataset_name, " (", dataset_id, ")\n", sep = "")
cat("\nUse these names later when selecting, cleaning, and graphing data.\n")

columns <- names(df)

for (i in seq_along(columns)){
  column <- columns[i]
  cat(sprintf("%3d. %s\n", i, column))
}

##############################################################################
# Step 6 - Inspect the data structure
##############################################################################

cat("\n=====================================\n")
cat("Step 6: Inspecting the structure of the data\n")
cat("=====================================\n")
cat("glimpse(df) shows the column names, data types, and sample values.\n")
cat("summary(df) gives a quick summary of each column.\n\n")

# glimpse(df)
# summary(df)

cat("\nQuestions to think about:\n")
cat("- Which columns are numbers?\n")
cat("- Which columns are text categories?\n")
cat("- Which columns may have missing values?\n")
cat("- Which 2 or 3 columns seem most useful for your project question?\n")

##############################################################################
# Step 7 - Select relevant columns
##############################################################################

cat("\n=====================================\n")
cat("Step 7: Selecting relevant columns\n")
cat("=====================================\n")

cat("We will select a few important columns to focus our analysis.\n\n")

selected_columns <- c("tree_id", "zip_city", "nta_name", "spc_common")

df_selected <- df %>%
  select(all_of(selected_columns))


##############################################################################
# Step 8 - Explore Selected column
##############################################################################

cat("\n=====================================\n")
cat("Step 8. Let's see the entries in column zip_city\n")
cat("=====================================\n")

vc_zip_city <- df_selected %>%
                   pull('zip_city') %>%
                   unique() %>%
                   sort()
# print(head(vc_zip_city, 20))

##############################################################################
# Step 9 - Display Selected column
##############################################################################

cat("\n=====================================\n")
cat("Step 9. Display the entries in column zip_city using for loop\n")
cat("=====================================\n")

for (i in seq_along(vc_zip_city)){
  zip_city <- vc_zip_city[i]
  cat(sprintf("%3d. %s\n", i, zip_city))
}


cat("\nThink about this:\n")
cat("- Which columns are most useful for your team question?\n")
cat("- Do you need location data? Categories? Numeric values?\n\n")

##############################################################################
# Step 10 - Clean the data
##############################################################################

cat("=====================================\n")
cat("Step 10: Cleaning the data\n")
cat("=====================================\n")

cat("Removing rows with missing (NA) values...\n\n")

df_clean <- df_selected %>%
  filter(!is.na(tree_id),
         !is.na(zip_city),
         !is.na(nta_name),
         !is.na(spc_common))

message("Rows with missing values removed.")

cat("\nRemoving rows with empty values...\n\n")

df_clean <- df_clean %>%
  filter(zip_city != "",
         nta_name != "",
         spc_common != "")

message("Empty values removed.")

cat("\nCleaned dataset preview:\n")
cat("Number of rows:   ", nrow(df_clean), "\n", sep = "")
# print(head(df_clean, 5))

cat("\nRows remaining after cleaning: ", nrow(df_clean), "\n", sep = "")

##############################################################################
# Step 11 - Remove duplicate rows
##############################################################################

cat("=====================================\n")
cat("Step 11: Removing duplicate rows\n")
cat("=====================================\n")

cat("Duplicate rows are identical rows that appear more than once.\n")
cat("We remove them to avoid counting the same data multiple times.\n\n")

rows_before_dedup <- nrow(df_clean)

cat("Removing duplicate rows...\n\n")

df_clean <- df_clean %>%
  distinct()

rows_after_dedup <- nrow(df_clean)

message("Duplicate rows removed.")

cat("\nDuplicate removal results:\n")
cat("Rows before cleaning: ", rows_before_dedup, "\n", sep = "")
cat(" Rows after cleaning: ", rows_after_dedup, "\n", sep = "")
cat("        Rows removed: ", rows_before_dedup - rows_after_dedup, "\n\n", sep = "")

cat("\nThe dataset is now cleaned.\n\n")

##############################################################################
# Step 12 - Transform the data
##############################################################################

cat("\n=====================================\n")
cat("Step 12: Transforming the data\n")
cat("=====================================\n")

cat("Transforming data means changing it so it is easier to understand,\n")
cat("analyze, and visualize.\n\n")

cat("We will:\n")
cat("- clean extra spaces from text columns\n")
cat("- create a combined location label\n")
cat("- create a cleaned species name column\n")
cat("- new column location_label\n")
cat("- new column spc_common_clean\n")
cat("- new column called Borough\n\n")
zip_city_clean <- tolower(zip_city)
df_transformed <- df_clean %>%
  mutate(
    zip_city = trimws(zip_city),
    nta_name = trimws(nta_name),
    spc_common = trimws(spc_common),
    location_label = paste(zip_city, nta_name, sep = " - "),
    spc_common_clean = if_else(spc_common == "", "Unknown", spc_common),
    Borough = case_when(
      zip_city %in% c("astoria", "corona", "flushing", "jackson Heights", "cambria heights") ~ "Queens",
      zip_city %in% c("harlem", "washington heights", "upper east side", "upper west side") ~ "Manhattan",
      zip_city %in% c("williamsburg", "bushwick", "brooklyn heights", "brooklyn") ~ "Brooklyn",
      zip_city %in% c("bronx", "riverdale") ~ "Bronx",
      zip_city %in% c("staten island") ~ "Staten Island",
      TRUE ~ "Other"
    )
  )

message("Transformed data stored in df_transformed.")

# cat("\nPreview of transformed data:\n")
# print(head(df_transformed, 5))

cat("\n=====================================\n")

cat("=====================================\n")

# cat("\nPreview of transformed data:\n")
# print(head(df_transformed, 25))

cat("\nNew columns added:\n")


##############################################################################
# Step 13 - Analyze the data
##############################################################################

cat("\n=====================================\n")
cat("Step 13: Analyzing the data\n")
cat("=====================================\n")

cat("Question 1: How many trees are in each zip_city?\n\n")

trees_by_zip <- df_transformed %>%
  count(zip_city, sort = TRUE)

trees_by_zip_transformed <- df_transformed %>%
  count(zip_city, sort = TRUE)

# cat("Number of trees by zip_city:\n")
# print(head(trees_by_zip, 10))

cat("\nThink about this:\n")
cat("- Which zip_city has the most trees?\n")
cat("- Are there zip_city values that surprise you?\n\n")

cat("Question 2: What types of trees are in each zip_city?\n\n")

trees_by_zip_species <- df_transformed %>%
  count(zip_city, spc_common, sort = TRUE)

# cat("Tree counts by zip_city and species:\n")
# print(head(trees_by_zip_species, 10))

output_dir <- "data_out"

if (!dir.exists(output_dir)) {
  dir.create(output_dir)
  message("Created directory: ", output_dir)
}

##############################################################################
# Step 14 - Save to file
##############################################################################

cat("\n=====================================\n")
cat("Step 14: Save to file \n")
cat("===================================== \n")

write_csv(trees_by_zip, file.path(output_dir, "trees_by_zip.csv"))
write_csv(trees_by_zip_species, file.path(output_dir, "trees_by_zip_species.csv"))

message("Saved file to: ", file.path(output_dir, "trees_by_zip.csv"))
message("Saved file to: ", file.path(output_dir, "trees_by_zip_species.csv"))

##############################################################################
# Step 15 - Visualize number of trees by zip_city
##############################################################################
output_dir <- "chart_data_out"

# Create directory if it does not exist

if (!dir.exists(output_dir)) {
  dir.create(output_dir)
  message("Created directory: ", output_dir)
}

cat("\n=====================================\n")
cat("Step 15: Visualizing trees by zip_city \n")
cat("===================================== \n")

plot_trees_by_zip <- ggplot(trees_by_zip, aes(x = reorder(zip_city, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Number of Trees by zip_city",
    x = "zip_city",
    y = "Number of Trees"
  )

# Output your visualization to a file using file.path
chart_file <- file.path(output_dir, "trees_by_zip.png")

# Save the plot using ggplot
ggsave(chart_file, plot = plot_trees_by_zip, width = 8, height = 6, dpi = 300)

message("Saved chart file to: ", chart_file)

##############################################################################
# Step 16 - Visualize tree species by zip_city
##############################################################################

cat("\n=====================================\n")
cat("Step 16: Visualizing tree species by zip_city\n")
cat("=====================================\n")


plot_trees_by_zip_species <- ggplot(trees_by_zip_species, aes(x = reorder(spc_common, n), y = n)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ zip_city) +
  labs(
    title = "Tree Species Counts in Each zip_city",
    x = "Tree Species",
    y = "Count"
  )

# Output your visualization to a file using file.path
chart_file <- file.path(output_dir, "plot_trees_by_zip_species.png")

# Save the plot using ggplot
ggsave(chart_file, plot = plot_trees_by_zip_species, width = 8, height = 6, dpi = 300)
message("Saved chart file to: ", chart_file)

cat("\n=====================================\n")
cat("Script Completed Successfully!\n")
cat("=====================================\n")

