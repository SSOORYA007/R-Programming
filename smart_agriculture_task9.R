# ==============================================================================
# Integrated R Data Representation Framework - Smart Agriculture (External)
# TASK 9: Integrate, Test and Refine the Complete Smart Agriculture R Framework
# ==============================================================================

# ------------------------------------------------------------------------------
# STAGE 1: Reusable Integrated Components (Tasks 2-8 Unified)
# ------------------------------------------------------------------------------
valid_crops <- c("Wheat", "Rice", "Maize", "Soybean")
valid_soils <- c("Loam", "Clay", "Sandy")
crop_prices <- c(Wheat = 250, Rice = 320, Maize = 210, Soybean = 280)

# Task 3: Measurement-safe parser
safe_num <- function(x, lo, hi) {
  num <- suppressWarnings(as.numeric(x))
  bad_str <- sum(is.na(num) & !is.na(x) & trimws(as.character(x)) != "NA")
  out_rng <- !is.na(num) & (num < lo | num > hi)
  num[out_rng] <- NA_real_
  list(values = num, coerced_na = bad_str, out_of_range = sum(out_rng))
}

# Task 7: Strict S4 entity class
setClass("CropPlotS4",
  slots = c(field_id = "character", crop = "character",
            area_ha = "numeric", moisture = "numeric"),
  validity = function(object) {
    if (is.na(object@area_ha) || object@area_ha <= 0)
      return("area_ha must be positive")
    if (is.na(object@moisture) || object@moisture < 0 || object@moisture > 100)
      return("moisture must be in [0, 100]")
    TRUE
  }
)

# Task 4: Safe matrix multiplication wrapper (dimension guard)
safe_matmul <- function(A, B) {
  if (ncol(A) != nrow(B))
    stop(sprintf("Dimension mismatch: %dx%d vs %dx%d",
                 nrow(A), ncol(A), nrow(B), ncol(B)))
  A %*% B
}

# Tasks 2-8: Integrated workflow (raw -> validated -> structured -> report)
run_agri_pipeline <- function(raw_df) {
  df <- raw_df
  df$Farm <- toupper(trimws(df$Farm))
  df$Crop_Raw <- trimws(df$Crop)
  df$Soil_Raw <- trimws(df$Soil)

  # Task 2/6: Fixed-level factors expose invalid categories as NA
  df$Crop <- factor(df$Crop_Raw, levels = valid_crops)
  df$Soil <- factor(df$Soil_Raw, levels = valid_soils)
  bad_crop <- sum(is.na(df$Crop))
  bad_soil <- sum(is.na(df$Soil))

  # Task 3: Safe numeric parsing & range sanitization
  m_res <- safe_num(df$Moisture, 0, 100)
  t_res <- safe_num(df$Temp_C, 0, 55)
  a_res <- safe_num(df$Area_ha, 0.1, 1000)

  # Median imputation for clean analysis-ready table
  df$Moisture <- ifelse(is.na(m_res$values),
                        round(median(m_res$values, na.rm = TRUE), 1), m_res$values)
  df$Temp_C   <- ifelse(is.na(t_res$values),
                        round(median(t_res$values, na.rm = TRUE), 1), t_res$values)
  df$Area_ha  <- ifelse(is.na(a_res$values),
                        round(median(a_res$values, na.rm = TRUE), 1), a_res$values)

  # Replace invalid categories with mode/fallback for reporting
  df$Crop[is.na(df$Crop)] <- "Wheat"
  df$Soil[is.na(df$Soil)] <- "Loam"

  # Task 4: Farm x Crop yield & production matrix
  y_mat <- tapply(df$Yield_t_ha, list(df$Farm, df$Crop), mean)
  y_mat[is.na(y_mat)] <- 0
  a_mat <- tapply(df$Area_ha, list(df$Farm, df$Crop), sum)
  a_mat[is.na(a_mat)] <- 0
  prod_mat <- y_mat * a_mat
  p_vec <- matrix(crop_prices[colnames(prod_mat)], ncol = 1)
  rev_mat <- safe_matmul(prod_mat, p_vec)

  # Task 5: 3D observation array (Farm x Metric x Week=1 snapshot)
  obs_arr <- array(c(tapply(df$Moisture, df$Farm, mean),
                     tapply(df$Temp_C, df$Farm, mean)),
                   dim = c(length(unique(df$Farm)), 2, 1),
                   dimnames = list(Farm = sort(unique(df$Farm)),
                                   Metric = c("Moisture", "Temp_C"),
                                   Week = "W1"))

  # Task 8: Final analysis-ready metrics & alerts
  df$Prod_t  <- round(df$Area_ha * df$Yield_t_ha, 2)
  df$Revenue <- round(df$Prod_t * crop_prices[as.character(df$Crop)], 1)
  df$Alert   <- ifelse(df$Moisture < 30, "Irrigation", "OK")

  list(
    clean_df = df[, c("Field_ID", "Farm", "Crop", "Soil", "Area_ha",
                      "Moisture", "Temp_C", "Prod_t", "Revenue", "Alert")],
    prod_mat = prod_mat,
    rev_mat  = rev_mat,
    obs_arr  = obs_arr,
    audit    = list(bad_crop = bad_crop, bad_soil = bad_soil,
                    moist_coerced = m_res$coerced_na,
                    moist_range = m_res$out_of_range,
                    temp_range = t_res$out_of_range,
                    area_range = a_res$out_of_range,
                    remaining_na = anyNA(df[, c("Crop","Soil","Area_ha",
                                                "Moisture","Temp_C")]))
  )
}

# ------------------------------------------------------------------------------
# STAGE 2: Execute Integrated Workflow on Raw Representative Dataset
# ------------------------------------------------------------------------------
cat("=== TASK 9: INTEGRATED WORKFLOW EXECUTION ===\n\n")
raw_data <- data.frame(
  Field_ID   = c("FL1", "FL2", "FL3", "FL4", "FL5", "FL6"),
  Farm       = c(" farm_a", "FARM_B", "farm_a ", "Farm_C", "farm_b", "farm_c"),
  Crop       = c("Wheat", "Rice", "Wheatt", "Maize", "Soybean", "Rice"),
  Soil       = c("Loam", "Clay", "Loam", "Peat", "Sandy", "Clay"),
  Area_ha    = c(4.5, 6.0, -2.0, 3.5, 5.0, 4.0),
  Moisture   = c("28.5", "41.0", "118.0", "bad", "-4.0", "33.5"),
  Temp_C     = c(31.2, 27.5, NA, 32.8, 72.0, 29.0),
  Yield_t_ha = c(4.0, 4.8, 3.8, 5.2, 3.6, 4.6),
  stringsAsFactors = FALSE
)

cat("Raw Dataset Issues -> Typo Crop:'Wheatt', Bad Soil:'Peat', Area:-2,\n")
cat("  Moisture:'118.0','bad','-4.0', Temp: NA & 72.0\n\n")

res <- run_agri_pipeline(raw_data)
cat("Cleaned & Analysis-Ready Output Table:\n")
print(res$clean_df)
cat(sprintf("\nAudit | Bad Crop:%d | Bad Soil:%d | Moist Coerced:%d | OutRange(M/T/A):%d/%d/%d | AnyNA:%s\n",
    res$audit$bad_crop, res$audit$bad_soil, res$audit$moist_coerced,
    res$audit$moist_range, res$audit$temp_range, res$audit$area_range,
    res$audit$remaining_na))
cat("Farm Revenue Matrix ($):\n"); print(res$rev_mat)

# ------------------------------------------------------------------------------
# STAGE 3: Systematic Test Suite (8 Automated Test Cases)
# ------------------------------------------------------------------------------
cat("\n=== SYSTEMATIC TEST SUITE (8 CASES) ===\n\n")
t_results <- data.frame(
  ID = c("T1", "T2", "T3", "T4", "T5", "T6", "T7", "T8"),
  Category = c("Correctness", "Missing NA", "Invalid Crop", "Invalid Soil",
               "Dim Mismatch", "Coercion", "Range Guard", "S4 Validity"),
  Pass = c(
    nrow(res$clean_df) == 6 && sum(res$clean_df$Prod_t) > 0,
    !res$audit$remaining_na,
    res$audit$bad_crop == 1,
    res$audit$bad_soil == 1,
    inherits(tryCatch(safe_matmul(matrix(1:4,2), matrix(1:6,3)),
                      error = function(e) e), "error"),
    res$audit$moist_coerced == 1,
    res$audit$moist_range == 2 && res$audit$temp_range == 1 && res$audit$area_range == 1,
    inherits(tryCatch(new("CropPlotS4", field_id="X", crop="Rice",
                          area_ha=-5, moisture=30), error = function(e) e), "error")
  ),
  stringsAsFactors = FALSE
)
print(t_results)
cat("Summary: Passed", sum(t_results$Pass), "/", nrow(t_results), "tests.\n")

# ------------------------------------------------------------------------------
# STAGE 4: Failure & Refinement Log
# ------------------------------------------------------------------------------
cat("\n=== FAILURE & REFINEMENT LOG ===\n\n")
refine_log <- data.frame(
  Issue = c("F1. Silent NA crop typo", "F2. String moisture math crash",
            "F3. Non-conformable matmul", "F4. Invalid S3 negative area"),
  Refinement = c("Fixed-level factor + fallback audit",
                 "safe_num() w/ suppressWarnings & bounds",
                 "safe_matmul() dimension pre-check",
                 "Migrated core entity to S4 validity"),
  Status = rep("FIXED", 4),
  stringsAsFactors = FALSE
)
print(refine_log)
