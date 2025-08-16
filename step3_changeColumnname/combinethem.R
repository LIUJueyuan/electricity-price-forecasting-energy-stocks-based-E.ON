library(dplyr)
library(purrr)

DAX <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname/renamed_files/DAX_POSIX_renamed.csv")
EON <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname/renamed_files/EON_POSIX_renamed.csv")
Gas <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname/renamed_files/Gas_POSIX_renamed.csv")
VDAXNEW <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname/renamed_files/VDAXNEW_POSIX_renamed.csv")
WTI <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname/renamed_files/WTI_POSIX_renamed.csv")
qra <- read.csv("D:/Personal/study/CS/PythonSeminar/github/Stock/step2_qraEp/daily_avg_q50.csv")

# Force the first column of each dataframe to be renamed to "Date"
names(DAX)[1] <- "Date"
names(EON)[1] <- "Date"
names(Gas)[1] <- "Date"
names(VDAXNEW)[1] <- "Date"
names(WTI)[1] <- "Date"

# Convert qra's 'date' column to 'Date'
qra <- qra %>%
  mutate(Date = as.POSIXct(date, format = "%Y-%m-%d")) %>%
  select(-date) # Remove the old 'date' column if you don't need it

to_POSIX <- function(df) {
  df$Date <- as.POSIXct(as.character(df$Date))
  return(df)
}

EON <- to_POSIX(EON)
DAX_aligned <- to_POSIX(DAX)
Gas_aligned <- to_POSIX(Gas)
VDAXNEW_aligned <- to_POSIX(VDAXNEW)
WTI_aligned <- to_POSIX(WTI)

# Step 5: Left join all tables by trading day
merged_df <- EON %>%
  left_join(DAX_aligned, by = "Date") %>%
  left_join(Gas_aligned, by = "Date") %>%
  left_join(VDAXNEW_aligned, by = "Date") %>%
  left_join(WTI_aligned, by = "Date") %>%
  left_join(qra, by = "Date") # Change 'date' to 'Date' here

library(dplyr)
merged_df <- merged_df %>% select(-X)
write.csv(merged_df, "D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname/mergedStock.csv")

names(merged_df)

library(dplyr)
library(TTR)

merged_df <- merged_df %>%
  rename(
    EON_Close = EON_POSIX_ClosingPrice,
    EON_NetValue = EON_POSIX_NetValue,
    EON_DailyChangePct = EON_POSIX_Daily_Change_Pct,
    EON_Open = EON_POSIX_OpeningPrice,
    EON_Low = EON_POSIX_LowPrice,
    EON_High = EON_POSIX_HighPrice,
    EON_Volume = EON_POSIX_Volume,
    EON_TradingValue_EUR = EON_POSIX_TradingValue_EUR,
    EON_Flow = EON_POSIX_Flow,
    
    DAX_Close = DAX_POSIX_ClosingPrice,
    DAX_NetValue = DAX_POSIX_Net.Value, # Note the .Value here
    DAX_DailyChangePct = DAX_POSIX_Daily_Change_Pct,
    DAX_Open = DAX_POSIX_OpeningPrice,
    DAX_Low = DAX_POSIX_LowPrice,
    DAX_High = DAX_POSIX_HighPrice,
    DAX_Volume = DAX_POSIX_Volume,
    DAX_TradingValue_EUR = DAX_POSIX_TradingValue_EUR,
    DAX_Flow = DAX_POSIX_Flow,
    
    Gas_Close = Gas_POSIX_ClosingPrice,
    Gas_NetValue = Gas_POSIX_NetValue,
    Gas_DailyChangePct = Gas_POSIX_Daily_Change_Pct,
    Gas_Open = Gas_POSIX_OpeningPrice,
    Gas_Low = Gas_POSIX_LowPrice,
    Gas_High = Gas_POSIX_HighPrice,
    
    VDAXNEW_Close = VDAXNEW_POSIX_ClosingPrice,
    VDAXNEW_NetValue = VDAXNEW_POSIX_Net_value,
    VDAXNEW_DailyChangePct = VDAXNEW_POSIX_Daily_Change_Pct,
    VDAXNEW_Open = VDAXNEW_POSIX_OpeningPrice,
    VDAXNEW_Low = VDAXNEW_POSIX_LowPrice,
    VDAXNEW_High = VDAXNEW_POSIX_HighPrice,
    
    WTI_Close = WTI_POSIX_ClosingPrice,
    WTI_NetValue = WTI_POSIX_Net_value,
    WTI_DailyChangePct = WTI_POSIX_Daily_Change_Pct,
    WTI_Open = WTI_POSIX_OpeningPrice,
    WTI_Low = WTI_POSIX_LowPrice,
    WTI_High = WTI_POSIX_HighPrice,
    
    Elec_Pred_DailyAvgPrice = daily_avg_price # Your electricity price prediction average value
  ) %>%
  arrange(Date)

merged_df <- merged_df %>%
  mutate(
    # Calculate E.ON stock daily log return
    EON_LogReturn = c(NA, diff(log(EON_Close))),
    Target_EON_LogReturn = lead(EON_LogReturn, 1)
  )

merged_df <- merged_df %>%
  mutate(
    # E.ON stock intraday volatility (based on daily high, low, and previous day's closing price)
    # Using the daily closing price as reference: (High - Low) / Close
    EON_DailyVolatility = (EON_High - EON_Low) / EON_Close,
    # Or use the true range percentage (part of ATR)
    EON_TrueRange = pmax(EON_High - EON_Low, abs(EON_High - lag(EON_Close, 1)), abs(EON_Low - lag(EON_Close, 1))),
    
    # E.ON volume log
    EON_Volume_Log = log(EON_Volume + 1), # Add 1 to avoid log(0)
    # E.ON volume percentage change
    EON_Volume_PctChange = (EON_Volume - lag(EON_Volume, 1)) / lag(EON_Volume, 1),
    
    # E.ON trading value EUR log
    EON_TradingValue_EUR_Log = log(EON_TradingValue_EUR + 1),
    # E.ON trading value EUR percentage change
    EON_TradingValue_EUR_PctChange = (EON_TradingValue_EUR - lag(EON_TradingValue_EUR, 1)) / lag(EON_TradingValue_EUR, 1),
    
    # Price gap (Gap) - difference percentage between today's opening price and yesterday's closing price
    EON_Gap_Pct = (EON_Open - lag(EON_Close, 1)) / lag(EON_Close, 1)
    
    # EON_DailyChangePct (original daily change percentage) can also be used directly as a feature
  )

merged_df <- merged_df %>%
  mutate(
    # Calculate the absolute daily change in electricity price prediction (today's price - yesterday's price)
    Elec_Pred_DailyChange = Elec_Pred_DailyAvgPrice - lag(Elec_Pred_DailyAvgPrice, 1)
  )

merged_df <- merged_df %>%
  mutate(
    DAX_LogReturn = c(NA, diff(log(DAX_Close))),
    Gas_LogReturn = c(NA, diff(log(Gas_Close))),
    VDAXNEW_LogReturn = c(NA, diff(log(VDAXNEW_Close))),
    WTI_LogReturn = c(NA, diff(log(WTI_Close)))
  )

merged_df <- merged_df %>%
  mutate(
    Elec_Pred_DailyChange_Lag1 = lag(Elec_Pred_DailyChange, 1),
    Elec_Pred_DailyChange_Lag2 = lag(Elec_Pred_DailyChange, 2),
    Elec_Pred_DailyChange_Lag3 = lag(Elec_Pred_DailyChange, 3),
    
    EON_LogReturn_Lag1 = lag(EON_LogReturn, 1),
    EON_LogReturn_Lag2 = lag(EON_LogReturn, 2),
    EON_LogReturn_Lag3 = lag(EON_LogReturn, 3),
    
    EON_DailyVolatility_Lag1 = lag(EON_DailyVolatility, 1),
    EON_DailyVolatility_Lag2 = lag(EON_DailyVolatility, 2),
    EON_DailyVolatility_Lag3 = lag(EON_DailyVolatility, 3),
    
    EON_Volume_PctChange_Lag1 = lag(EON_Volume_PctChange, 1),
    EON_Volume_PctChange_Lag2 = lag(EON_Volume_PctChange, 2),
    EON_Volume_PctChange_Lag3 = lag(EON_Volume_PctChange, 3),
    
    EON_TradingValue_EUR_PctChange_Lag1 = lag(EON_TradingValue_EUR_PctChange, 1),
    EON_TradingValue_EUR_PctChange_Lag2 = lag(EON_TradingValue_EUR_PctChange, 2),
    EON_TradingValue_EUR_PctChange_Lag3 = lag(EON_TradingValue_EUR_PctChange, 3),
    
    EON_Gap_Pct_Lag1 = lag(EON_Gap_Pct, 1),
    EON_Gap_Pct_Lag2 = lag(EON_Gap_Pct, 2),
    EON_Gap_Pct_Lag3 = lag(EON_Gap_Pct, 3),
    
    DAX_LogReturn_Lag1 = lag(DAX_LogReturn, 1),
    DAX_LogReturn_Lag2 = lag(DAX_LogReturn, 2),
    DAX_LogReturn_Lag3 = lag(DAX_LogReturn, 3),
    
    Gas_LogReturn_Lag1 = lag(Gas_LogReturn, 1),
    Gas_LogReturn_Lag2 = lag(Gas_LogReturn, 2),
    Gas_LogReturn_Lag3 = lag(Gas_LogReturn, 3),
    
    VDAXNEW_LogReturn_Lag1 = lag(VDAXNEW_LogReturn, 1),
    VDAXNEW_LogReturn_Lag2 = lag(VDAXNEW_LogReturn, 2),
    VDAXNEW_LogReturn_Lag3 = lag(VDAXNEW_LogReturn, 3),
    
    WTI_LogReturn_Lag1 = lag(WTI_LogReturn, 1),
    WTI_LogReturn_Lag2 = lag(WTI_LogReturn, 2),
    WTI_LogReturn_Lag3 = lag(WTI_LogReturn, 3)
  )

# 1. Check the total number of NA values in the entire dataframe
total_na_count <- sum(is.na(merged_df))
print(paste("\nTotal number of NA values in the dataframe:", total_na_count))

# 2. Check the number of NA values in each column
na_counts_per_column <- colSums(is.na(merged_df))
print("\nNumber of NA values in each column:\n")
print(na_counts_per_column)

# 3. Check the percentage of NA values in each column
na_percentage_per_column <- colMeans(is.na(merged_df)) * 100
print("\nPercentage of NA values in each column:\n")
print(na_percentage_per_column)

library(tidyr)

merged_df <- merged_df %>%
  mutate(Date = as.Date(Date)) %>%
  arrange(Date) # Ensure data is sorted by date

# Filter data after 2023-01-01
merged_df_after <- merged_df %>%
  filter(Date >= as.Date("2023-01-01"))

# Check the dimensions of the filtered dataframe
print("\nDimensions of the dataframe after filtering by date:")
print(dim(merged_df_after))

# Check the first few rows of the filtered dataframe to confirm the date range
print("\nFirst 5 rows of the dataframe after filtering by date:")
print(head(merged_df_after))

df_final_clean <- merged_df_after %>%
  drop_na()

write.csv(df_final_clean, file = "D:/Personal/study/CS/PythonSeminar/github/Stock/step3_changeColumnname/allclean.csv", row.names = FALSE)
