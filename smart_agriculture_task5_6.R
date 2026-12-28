# ==============================================================================
# Integrated R Data Representation Framework - Smart Agriculture (External)
# TASK 5: Create a Multi-Dimensional Farm Observation Array Model
# TASK 6: Build an Integrated Farm Record, Factor and Data-Frame Layer
# ==============================================================================

# ------------------------------------------------------------------------------
# TASK 5: Multi-Dimensional Farm Observation Array Model (3 x 3 x 3)
# ------------------------------------------------------------------------------
cat("=== TASK 5: MULTI-DIMENSIONAL FARM OBSERVATION ARRAY ===\n\n")

farms   <- c("Farm_A", "Farm_B", "Farm_C")
metrics <- c("Moisture_Pct", "Temp_C", "pH_Level")
weeks   <- c("Week_1", "Week_2", "Week_3")

# Sensor values organized by Week (each slice = 3 Farms x 3 Metrics, col-wise)
obs_values <- c(
  # Week 1: Moisture (3), Temp (3), pH (3)
  32.5, 41.0, 26.8,   29.8, 27.2, 32.1,   6.4, 6.8, 5.9,
  # Week 2: Moisture (3), Temp (3), pH (3)
  30.2, 39.5, 24.5,   31.0, 28.0, 33.4,   6.5, 6.7, 5.8,
  # Week 3: Moisture (3), Temp (3), pH (3)
  28.4, 42.3, 25.2,   31.6, 27.5, 32.8,   6.6, 6.9, 6.0
)

farm_obs_array <- array(
  obs_values,
  dim = c(3, 3, 3),
  dimnames = list(Farm = farms, Metric = metrics, Week = weeks)
)

cat("Array Dimensions (Farms x Metrics x Weeks):", dim(farm_obs_array), "\n\n")
cat("Full 3D Observation Array:\n")
print(farm_obs_array)

# Slice for Week 2 and multi-week aggregations using apply()
cat("\nWeek 2 Snapshot Slice:\n")
print(farm_obs_array[, , "Week_2"])

farm_metric_avg <- round(apply(farm_obs_array, c(1, 2), mean), 2)
cat("\nMean per Farm & Metric (across 3 Weeks):\n")
print(farm_metric_avg)

overall_metric_avg <- round(apply(farm_obs_array, 2, mean), 2)
cat("\nOverall Metric Averages (all Farms & Weeks):\n")
print(overall_metric_avg)

# ------------------------------------------------------------------------------
# TASK 6: Integrated Farm Record, Factor and Data-Frame Layer
# ------------------------------------------------------------------------------
cat("\n=== TASK 6: INTEGRATED FARM RECORD, FACTOR & DATA-FRAME LAYER ===\n\n")

# Categorical (nominal) and ordered factors
crop_factor <- factor(c("Wheat", "Rice", "Maize", "Wheat", "Rice", "Maize"))
irrigation_factor <- factor(c("Drip", "Flood", "Sprinkler", "Drip", "Flood", "Drip"))
soil_health_ord <- factor(
  c("Good", "Optimal", "Poor", "Moderate", "Good", "Moderate"),
  levels  = c("Poor", "Moderate", "Good", "Optimal"),
  ordered = TRUE
)

# Unified farm record data frame
farm_records_df <- data.frame(
  Record_ID    = 201L:206L,
  Farm         = c("Farm_A", "Farm_B", "Farm_C", "Farm_A", "Farm_B", "Farm_C"),
  Crop         = crop_factor,
  Area_ha      = c(4.5, 6.0, 3.2, 5.0, 4.8, 3.5),
  Irrigation   = irrigation_factor,
  Soil_Health  = soil_health_ord,
  Avg_Moisture = c(30.4, 40.9, 25.5, 33.1, 38.7, 28.0),
  Avg_Temp_C   = c(30.8, 27.6, 32.8, 30.2, 28.1, 31.9),
  Avg_pH       = c(6.5, 6.8, 5.9, 6.4, 6.7, 6.1),
  stringsAsFactors = FALSE
)

cat("Integrated Farm Records Data Frame:\n")
print(farm_records_df)

cat("\nSoil Health Frequency (Ordered Factor Levels):\n")
print(table(farm_records_df$Soil_Health))

cat("\nCross-Tabulation (Crop vs Soil Health):\n")
print(table(Crop = farm_records_df$Crop, Health = farm_records_df$Soil_Health))

cat("\nAverage Moisture by Crop (aggregate):\n")
print(aggregate(Avg_Moisture ~ Crop, data = farm_records_df, FUN = mean))

# Ordered factor comparison: plots at Moderate health or lower
attention_df <- farm_records_df[farm_records_df$Soil_Health <= "Moderate",
                                c("Record_ID", "Farm", "Crop", "Soil_Health", "Avg_Moisture")]
cat("\nPlots Requiring Attention (Soil Health <= Moderate):\n")
print(attention_df)

# Integrated master layer combining Task 5 array & Task 6 records/factors
farm_record_layer <- list(
  obs_array      = farm_obs_array,
  farm_means     = farm_metric_avg,
  records_table  = farm_records_df,
  factor_levels  = list(Crop = levels(crop_factor),
                        Irrigation = levels(irrigation_factor),
                        Soil_Health = levels(soil_health_ord)),
  attention_list = attention_df
)

cat("\nLayer Verification | Missing Values:", anyNA(farm_records_df),
    "| Objects in Master Layer:", length(farm_record_layer), "\n")
cat("\nStructure of Farm Records Data Frame:\n")
str(farm_records_df)
