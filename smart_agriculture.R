# ==============================================================================
# Integrated R Data Representation Framework
# Smart Agriculture and Crop Monitoring System (External Assignment)
# ==============================================================================
# TASK 1: Formulate the Platform Enquiry and Create the Data Architecture Blueprint
# TASK 2: Design a Robust Farm and Field Core-Data Representation
# ==============================================================================

# ------------------------------------------------------------------------------
# TASK 1: Platform Enquiry and Data Architecture Blueprint
# ------------------------------------------------------------------------------

cat("==============================================================\n")
cat("TASK 1: PLATFORM ENQUIRY & DATA ARCHITECTURE BLUEPRINT\n")
cat("==============================================================\n\n")

# 1(a) Platform Enquiry (Core monitoring questions & objectives)
platform_enquiry <- list(
  system_name = "Smart Agriculture and Crop Monitoring System",
  objective   = "Monitor field health, soil conditions, and irrigation needs using R.",
  key_questions = c(
    "1. Which fields have low soil moisture and require irrigation?",
    "2. How do soil nutrients (N, P, K) vary across different fields?",
    "3. What is the growth stage and condition of each crop over time?",
    "4. Which fields have missing or abnormal sensor readings?"
  ),
  target_kpis = c("Soil Moisture (%)", "Temperature (C)", "NPK Levels", "Yield Estimate (t/ha)")
)

cat("System Name:", platform_enquiry$system_name, "\n")
cat("Objective  :", platform_enquiry$objective, "\n\n")
cat("Key Platform Enquiry Questions:\n")
for (q in platform_enquiry$key_questions) {
  cat(" ", q, "\n")
}
cat("\nTarget KPIs:", paste(platform_enquiry$target_kpis, collapse = ", "), "\n")

# 1(b) Data Architecture Blueprint (Mapped using a data frame)
data_blueprint <- data.frame(
  Layer = c("1. Metadata", "2. Field Profile", "3. Soil Sensors",
            "4. Time Series", "5. Unified Core", "6. Master Hub"),
  Entity = c("Farm & Platform Info", "Field Attributes", "Soil NPK Levels",
             "Weekly Crop Metrics", "Farm & Field Table", "Integrated Framework"),
  R_Structure = c("List", "Vectors & Factors", "Matrix (2D)",
                  "Array (3D)", "Data Frame", "Nested List"),
  Data_Types = c("character", "integer, double, character, logical, factor",
                 "numeric", "numeric", "mixed columns", "all core objects"),
  stringsAsFactors = FALSE
)

cat("\nData Architecture Blueprint:\n")
print(data_blueprint)


# ------------------------------------------------------------------------------
# TASK 2: Farm and Field Core-Data Representation
# ------------------------------------------------------------------------------

cat("\n==============================================================\n")
cat("TASK 2: FARM AND FIELD CORE-DATA REPRESENTATION\n")
cat("==============================================================\n\n")

# 2(a) Atomic Vectors (Core field attributes with explicit types)
field_id        <- c(101L, 102L, 103L, 104L)                     # integer
field_name      <- c("North Plot", "East Plot", "South Plot", "West Plot") # character
area_ha         <- c(4.5, 6.0, 3.2, 5.8)                         # double (numeric)
soil_moisture   <- c(28.5, 42.0, 22.1, 37.8)                     # double (%)
temperature_c   <- c(31.2, 27.5, 33.0, 28.4)                     # double (Celsius)
irrigation_on   <- c(TRUE, FALSE, TRUE, FALSE)                   # logical

cat("2(a) Field ID Vector (integer):\n")
print(field_id)
cat("Data Type:", typeof(field_id), "\n\n")

cat("Soil Moisture Vector (%):\n")
print(soil_moisture)
cat("Data Type:", typeof(soil_moisture), "\n\n")

# 2(b) Factors (Categorical & ordered crop data)
crop_type <- factor(c("Wheat", "Rice", "Maize", "Wheat"))
growth_stage <- factor(
  c("Flowering", "Vegetative", "Seedling", "Maturity"),
  levels  = c("Seedling", "Vegetative", "Flowering", "Maturity"),
  ordered = TRUE
)

cat("2(b) Crop Type (Factor):\n")
print(crop_type)
cat("\nGrowth Stage (Ordered Factor):\n")
print(growth_stage)

# 2(c) 2D Matrix (Soil nutrient levels: N, P, K in mg/kg across 4 fields)
nutrient_values <- c(
  140, 45, 180,
  110, 38, 150,
   95, 30, 120,
  135, 42, 175
)
soil_npk_matrix <- matrix(nutrient_values, nrow = 4, ncol = 3, byrow = TRUE)
rownames(soil_npk_matrix) <- field_name
colnames(soil_npk_matrix) <- c("Nitrogen_N", "Phosphorus_P", "Potassium_K")

cat("\n2(c) Soil NPK Matrix (4x3, mg/kg):\n")
print(soil_npk_matrix)

# 2(d) 3D Array (Weekly monitoring: 4 Fields x 2 Metrics x 2 Weeks)
weekly_data <- c(
  # Week 1: Moisture (4), Temperature (4)
  30.0, 43.5, 24.0, 39.0,  30.5, 27.0, 32.0, 28.0,
  # Week 2: Moisture (4), Temperature (4)
  28.5, 42.0, 22.1, 37.8,  31.2, 27.5, 33.0, 28.4
)
monitoring_array <- array(
  weekly_data,
  dim = c(4, 2, 2),
  dimnames = list(
    Field  = field_name,
    Metric = c("Moisture_Pct", "Temp_C"),
    Week   = c("Week_1", "Week_2")
  )
)

cat("\n2(d) Weekly Monitoring 3D Array:\n")
print(monitoring_array)

# 2(e) Core Data Frame (Unified Farm & Field Table)
farm_fields_df <- data.frame(
  Field_ID      = field_id,
  Field_Name    = field_name,
  Crop          = crop_type,
  Area_ha       = area_ha,
  Growth_Stage  = growth_stage,
  Moisture_Pct  = soil_moisture,
  Temp_C        = temperature_c,
  Irrigation_On = irrigation_on,
  stringsAsFactors = FALSE
)

cat("\n2(e) Unified Farm & Field Core Data Frame:\n")
print(farm_fields_df)

# 2(f) Integrated Master List (Combines Task 1 + Task 2)
smart_agri_framework <- list(
  enquiry          = platform_enquiry,
  blueprint        = data_blueprint,
  fields_table     = farm_fields_df,
  soil_npk_matrix  = soil_npk_matrix,
  monitoring_array = monitoring_array
)

# ------------------------------------------------------------------------------
# Basic Validation & Quick Insights
# ------------------------------------------------------------------------------

cat("\n==============================================================\n")
cat("DATA VALIDATION & QUICK SUMMARY\n")
cat("==============================================================\n\n")

cat("Missing values in core table:", anyNA(farm_fields_df), "\n")
cat("Dimensions of core table    :", dim(farm_fields_df)[1], "rows x",
    dim(farm_fields_df)[2], "columns\n")
cat("Total cultivated area (ha)  :", sum(farm_fields_df$Area_ha), "\n")
cat("Average soil moisture (%)   :", round(mean(farm_fields_df$Moisture_Pct), 2), "\n")

# Simple rule-based alert: fields with soil moisture below 30%
low_moisture_fields <- farm_fields_df[farm_fields_df$Moisture_Pct < 30,
                                      c("Field_ID", "Field_Name", "Crop", "Moisture_Pct")]
cat("\nFields Needing Irrigation (Moisture < 30%):\n")
print(low_moisture_fields)

cat("\nCore Table Structure:\n")
str(farm_fields_df)
