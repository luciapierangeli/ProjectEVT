# =========================================================
# FIX MONTH NAMES, REORDER COLUMNS, REMOVE EMPTY ROWS/COLS
# =========================================================

# 1. Set working directory
setwd("C:/Users/lucia/OneDrive/Desktop/TECNICO/2 semestre/statistic of extreme values/project")

# 2. Load dataset
df <- read.csv("Monthly_Burned_area_1980_2020_EUROPE_v1.csv", stringsAsFactors = FALSE)

# 3. Separate coordinates and monthly data
coords <- df[, 1:2]
time_data <- df[, -(1:2)]

# ---------------------------------------------------------
# 4. Clean the original column names
# Example: X1980.01 -> 1980-01
# ---------------------------------------------------------
old_names <- colnames(time_data)
clean_names <- gsub("^X", "", old_names)   # remove initial X
clean_names <- gsub("\\.", "-", clean_names)  # replace . with -

colnames(time_data) <- clean_names

# Check first names
head(colnames(time_data), 20)

# ---------------------------------------------------------
# 5. Build the correct chronological monthly order
# ---------------------------------------------------------
correct_order <- format(seq(as.Date("1980-01-01"),
                            as.Date("2020-12-01"),
                            by = "month"),
                        "%Y-%m")

# Keep only names that are present
existing_months <- intersect(correct_order, colnames(time_data))

cat("Number of monthly columns found:", length(existing_months), "\n")

# Reorder monthly data
time_data_ordered <- time_data[, existing_months, drop = FALSE]

# Rebuild dataset
df_ordered <- cbind(coords, time_data_ordered)

# ---------------------------------------------------------
# 6. Remove rows where ALL monthly values are NA
# ---------------------------------------------------------
df_no_empty_rows <- df_ordered[rowSums(!is.na(df_ordered[, -(1:2), drop = FALSE])) > 0, ]

# ---------------------------------------------------------
# 7. Remove columns where ALL values are NA
# ---------------------------------------------------------
keep_month_cols <- colSums(!is.na(df_no_empty_rows[, -(1:2), drop = FALSE])) > 0
df_clean <- cbind(df_no_empty_rows[, 1:2], df_no_empty_rows[, -(1:2), drop = FALSE][, keep_month_cols, drop = FALSE])

# ---------------------------------------------------------
# 8. Check result
# ---------------------------------------------------------
cat("Original dimensions: ", dim(df), "\n")
cat("Ordered dimensions:  ", dim(df_ordered), "\n")
cat("Final dimensions:    ", dim(df_clean), "\n")
cat("Remaining NA values: ", sum(is.na(df_clean)), "\n")

# Show first rows
head(df_clean)

# Open in RStudio viewer
View(df_clean)



## ---------------------------------------------------------
# 10. Focus on Southern Europe
# Definition used:
#   latitude between 35 and 45
#   longitude between -10 and 35
# ---------------------------------------------------------
df_south <- subset(df_clean, lat >= 35 & lat <= 45 & lon >= -10 & lon <= 35)

cat("Southern Europe dimensions: ", dim(df_south), "\n")
cat("Remaining NA values in Southern Europe subset: ", sum(is.na(df_south)), "\n")

# ---------------------------------------------------------
# 11. Keep only summer months: June, July, August
# ---------------------------------------------------------
summer_cols <- grep("-06$|-07$|-08$", colnames(df_south), value = TRUE)

# Build final summer dataset:
# keep lon and lat + summer months only
df_south_summer <- df_south[, c("lon", "lat", summer_cols)]

cat("Southern Europe summer dimensions: ", dim(df_south_summer), "\n")
cat("Number of summer month columns: ", length(summer_cols), "\n")
cat("Remaining NA values in summer subset: ", sum(is.na(df_south_summer)), "\n")

# Show selected summer columns
head(summer_cols, 20)

# Show first rows
head(df_south_summer)

# Open in RStudio viewer
View(df_south_summer)

# Save final dataset
write.csv2(df_south_summer,
           "Monthly_Burned_area_1980_2020_South_Europe_summer.csv",
           row.names = FALSE)

# =========================================================
# REMOVE COLUMNS WITH MORE THAN 50% MISSING VALUES
# =========================================================

# 1. Load dataset from the full file path
df <- read.csv2(
  "C:/Users/lucia/OneDrive/Desktop/TECNICO/2 semestre/statistic of extreme values/project/Monthly_Burned_area_1980_2020_South_Europe_summer.csv",
  stringsAsFactors = FALSE
)

# 2. Check dimensions before cleaning
cat("Original dimensions:", dim(df), "\n")

# 3. Compute proportion of missing values in each column
na_prop <- colMeans(is.na(df))

# 4. Keep only columns with at most 50% missing values
df_clean_50 <- df[, na_prop <= 0.50]

# 5. Check dimensions after cleaning
cat("New dimensions:", dim(df_clean_50), "\n")

# 6. Show which columns were removed
removed_cols <- names(na_prop[na_prop > 0.50])
cat("Number of removed columns:", length(removed_cols), "\n")
print(removed_cols)

# 7. View cleaned dataset
View(df_clean_50)

# 8. Save cleaned dataset
write.csv2(
  df_clean_50,
  "C:/Users/lucia/OneDrive/Desktop/TECNICO/2 semestre/statistic of extreme values/project/Monthly_Burned_area_1980_2020_South_Europe_summer_noHighMissing.csv",
  row.names = FALSE
)
# =========================================================
# CONVERT BURNED AREA FROM SQUARE METERS TO HECTARES
# =========================================================

# 1. Load dataset
df <- read.csv2(
  "C:/Users/lucia/OneDrive/Desktop/TECNICO/2 semestre/statistic of extreme values/project/Monthly_Burned_area_1980_2020_South_Europe_summer.csv",
  stringsAsFactors = FALSE
)

# 2. Convert all month columns from m² to hectares
# 1 hectare = 10,000 square meters
df[, -(1:2)] <- df[, -(1:2)] / 10000

# 3. Check first rows
head(df)

# 4. Save new dataset
write.csv2(
  df,
  "C:/Users/lucia/OneDrive/Desktop/TECNICO/2 semestre/statistic of extreme values/project/Monthly_Burned_area_1980_2020_South_Europe_summer_hectares.csv",
  row.names = FALSE
)

# 5. Open the converted dataset
View(df)
