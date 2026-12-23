# ==============================================================================
# Integrated R Data Representation Framework - Smart Agriculture (External)
# TASK 3: Create a Measurement-Safe Data Preparation Module
# TASK 4: Construct a Farm-by-Crop Matrix Processing Engine
# ==============================================================================

# ------------------------------------------------------------------------------
# TASK 3: Measurement-Safe Data Preparation Module
# ------------------------------------------------------------------------------
cat("=== TASK 3: MEASUREMENT-SAFE DATA PREPARATION MODULE ===\n\n")

# Raw field sensor data containing whitespace, text-encoded numbers, NAs & outliers
raw_sensor_df <- data.frame(
  Field_ID     = c(101L, 102L, 103L, 104L, 105L, 106L),
  Farm         = c("  farm_a ", "FARM_B", "farm_c  ", "Farm_D", "farm_a", "farm_b"),
  Crop         = c(" wheat", "RICE ", "maize", "Wheat", " rice", "maize "),
  Moisture_Pct = c("28.5", "115.0", "NA", "37.8", "-5.0", "31.2"),
  Temp_C       = c(31.2, 27.5, 78.0, NA, 29.4, 30.1),
  stringsAsFactors = FALSE
)

cat("Raw Sensor Data (before cleaning):\n")
print(raw_sensor_df)

# Measurement-safe preparation function
prepare_safe_data <- function(df) {
  clean <- df
  # 1. Standardize text fields (trim whitespace & normalize case)
  clean$Farm <- toupper(trimws(clean$Farm))
  clean$Crop <- tolower(trimws(clean$Crop))

  # 2. Safe numeric conversion & range validation
  clean$Moisture_Pct <- suppressWarnings(as.numeric(clean$Moisture_Pct))
  clean$Temp_C       <- suppressWarnings(as.numeric(clean$Temp_C))

  raw_na_moist <- sum(is.na(clean$Moisture_Pct))
  raw_na_temp  <- sum(is.na(clean$Temp_C))

  invalid_moist <- which(!is.na(clean$Moisture_Pct) &
                         (clean$Moisture_Pct < 0 | clean$Moisture_Pct > 100))
  invalid_temp  <- which(!is.na(clean$Temp_C) &
                         (clean$Temp_C < 0 | clean$Temp_C > 55))

  clean$Moisture_Pct[invalid_moist] <- NA
  clean$Temp_C[invalid_temp]        <- NA

  # 3. Median imputation for missing/invalid measurements
  med_moist <- median(clean$Moisture_Pct, na.rm = TRUE)
  med_temp  <- median(clean$Temp_C, na.rm = TRUE)
  clean$Moisture_Pct[is.na(clean$Moisture_Pct)] <- round(med_moist, 2)
  clean$Temp_C[is.na(clean$Temp_C)]             <- round(med_temp, 2)

  audit <- data.frame(
    Metric       = c("Moisture_Pct", "Temp_C"),
    Missing_Raw  = c(raw_na_moist, raw_na_temp),
    Out_Of_Range = c(length(invalid_moist), length(invalid_temp)),
    Imputed_Val  = c(round(med_moist, 2), round(med_temp, 2)),
    Remaining_NA = c(sum(is.na(clean$Moisture_Pct)), sum(is.na(clean$Temp_C))),
    stringsAsFactors = FALSE
  )

  list(clean_data = clean, audit_summary = audit)
}

prep_result <- prepare_safe_data(raw_sensor_df)
cat("\nData Quality Audit Summary:\n")
print(prep_result$audit_summary)
cat("\nCleaned & Measurement-Safe Data:\n")
print(prep_result$clean_data)
cat("Any Missing Values Remaining:", anyNA(prep_result$clean_data), "\n")

# ------------------------------------------------------------------------------
# TASK 4: Farm-by-Crop Matrix Processing Engine
# ------------------------------------------------------------------------------
cat("\n=== TASK 4: FARM-BY-CROP MATRIX PROCESSING ENGINE ===\n\n")

farms <- c("Farm_A", "Farm_B", "Farm_C", "Farm_D")
crops <- c("Wheat", "Rice", "Maize")

# Yield matrix (tonnes per hectare) and Area matrix (hectares)
yield_matrix <- matrix(
  c(3.8, 4.5, 5.2,
    4.1, 5.0, 4.7,
    3.5, 4.2, 5.5,
    4.4, 4.8, 4.9),
  nrow = 4, ncol = 3, byrow = TRUE,
  dimnames = list(Farm = farms, Crop = crops)
)

area_matrix <- matrix(
  c(4.0, 3.0, 2.5,
    3.5, 4.5, 2.0,
    2.5, 3.0, 4.0,
    5.0, 2.5, 3.0),
  nrow = 4, ncol = 3, byrow = TRUE,
  dimnames = list(Farm = farms, Crop = crops)
)

# Market price per tonne (USD/tonne)
crop_prices <- matrix(c(250, 320, 210), nrow = 3, ncol = 1,
                      dimnames = list(Crop = crops, Metric = "Price_Per_Tonne"))

# Reusable matrix processing engine
process_farm_crop_matrix <- function(y_mat, a_mat, p_vec) {
  prod_mat   <- y_mat * a_mat                       # Element-wise: total tonnes
  farm_total <- rowSums(prod_mat)
  farm_avg_y <- round(rowMeans(y_mat), 2)
  crop_total <- colSums(prod_mat)
  crop_avg_y <- round(colMeans(y_mat), 2)
  revenue    <- prod_mat %*% p_vec                  # Matrix multiplication

  list(
    production = prod_mat,
    farm_stats = data.frame(Total_Tonnes = farm_total, Avg_Yield = farm_avg_y,
                            Est_Revenue = as.numeric(revenue)),
    crop_stats = data.frame(Total_Tonnes = crop_total, Avg_Yield = crop_avg_y),
    top_farm   = names(which.max(farm_total)),
    top_crop   = names(which.max(crop_total)),
    transposed = t(y_mat)
  )
}

engine_out <- process_farm_crop_matrix(yield_matrix, area_matrix, crop_prices)

cat("Yield Matrix (tonnes/ha):\n")
print(yield_matrix)
cat("\nTotal Production Matrix (tonnes = Yield * Area):\n")
print(engine_out$production)
cat("\nFarm-Wise Summary & Revenue (Production %*% Prices):\n")
print(engine_out$farm_stats)
cat("\nCrop-Wise Summary:\n")
print(engine_out$crop_stats)
cat("\nTop Producing Farm:", engine_out$top_farm,
    "| Top Producing Crop:", engine_out$top_crop, "\n")
cat("\nTransposed Yield Matrix (Crop-by-Farm View):\n")
print(engine_out$transposed)
