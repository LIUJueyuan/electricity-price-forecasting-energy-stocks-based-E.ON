library(dplyr)
library(readr)
library(stringr)

# Step 1: Specify the path and files
folder_path <- "D:/Personal/study/CS/PythonSeminar/github/Stock/step1_cleanrawdata"
csv_files <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)

# Step 2: Create the output directory (if it does not exist)
output_folder <- file.path("D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname", "renamed_files")
if (!dir.exists(output_folder)) {
  dir.create(output_folder)
}

# Step 3: Read, modify column names, and save each file
lapply(csv_files, function(file_path) {
  # Extract the filename (without extension)
  file_name <- tools::file_path_sans_ext(basename(file_path))
  
  # Read the data
  df <- read_csv(file_path)
  
  # Modify column names: add file name prefix
  colnames(df) <- paste0(file_name, "_", colnames(df))
  
  # Build the output path
  output_path <- file.path(output_folder, paste0(file_name, "_renamed.csv"))
  
  # Save the modified file
  write_csv(df, output_path)
  
  # Print progress information
  cat("Processed:", file_name, "→ Saved to:", output_path, "\n")
})

# Completion message
cat("All files processed! Total files processed:", length(csv_files), "\nOutput directory:", output_folder)
