# verification file - STA 141B Assignment 1
# this file assumes the functions file has already been run
# and that df exists in the environment

# source the functions file first to load df
source("STA_141B_HW_1.R")

# 1. basic dimensions
cat("Number of rows:", nrow(df), "\n")
cat("Number of columns:", ncol(df), "\n")

# 2. signal strength summary - should all be negative
cat("\nSignal Strength Summary:\n")
print(summary(as.numeric(df$signal)))

# 3. check for any positive signal values - should return 0 rows
cat("\nRows with positive signal values:\n")
bad_signal <- df[!is.na(as.numeric(df$signal)) & as.numeric(df$signal) > 0, ]
print(nrow(bad_signal))

# 4. check for NA values
cat("\nRows with NA signal:\n")
na_rows <- df[is.na(as.numeric(df$signal)), ]
print(nrow(na_rows))

# 5. unique devices
cat("\nUnique detected MAC addresses:", length(unique(df$mac)), "\n")
cat("Unique detecting devices:", length(unique(df$id)), "\n")

# 6. device type breakdown
cat("\nDevice type breakdown:\n")
print(table(df$device_type))

# 7. channel breakdown
cat("\nChannel breakdown:\n")
print(table(df$channel))

# 8. histogram of signal strength after fix
par(mar = c(4, 4, 2, 2))
hist(as.numeric(df$signal),
     main = "Signal Strength Distribution After Fix",
     xlab = "Signal (dBm)",
     col = "lightblue")

# 9. verify metadata repeats correctly
cat("\nFirst 10 rows of data frame:\n")
print(head(df, 10))

