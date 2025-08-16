library(dplyr)
library(lubridate)

# Set path and date column name
folder_path <- "D:/Personal/study/CS/PythonSeminar/github/Stock/raw"
date_col <- "Date"
output_suffix <- "_POSIX"

# Read a single file for preview
preview_file <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)[1]
df_preview <- read.csv(preview_file, stringsAsFactors = FALSE)
df_preview[[date_col]] <- as.character(df_preview[[date_col]])
df_preview[[date_col]] <- parse_date_time(df_preview[[date_col]], orders = "d-b-y", tz = "CET")

# Print preview of the first 6 rows of the date column
cat("=== Preview file:", basename(preview_file), "converted date examples ===\n")
print(head(df_preview[[date_col]]))

# Function to convert dates in CSV files
convert_dates_in_csv_files <- function(folder_path, date_col = "Date", output_suffix = "_converted") {
  Sys.setlocale("LC_TIME", "C")
  file_list <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)
  
  for (file in file_list) {
    df <- read.csv(file, stringsAsFactors = FALSE)
    
    if (date_col %in% names(df)) {
      df[[date_col]] <- as.character(df[[date_col]])
      df[[date_col]] <- parse_date_time(df[[date_col]], orders = "d-b-y", tz = "CET")
    } else {
      message(paste("Warning: No date column", date_col, "in", basename(file)))
    }
    
    output_file <- file.path(folder_path,
                             paste0(tools::file_path_sans_ext(basename(file)), output_suffix, ".csv"))
    write.csv(df, output_file, row.names = FALSE)
    message(paste("Converted:", output_file))
  }
}

# Execute batch conversion and save
convert_dates_in_csv_files(folder_path, date_col, output_suffix)
