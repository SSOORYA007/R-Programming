# ==============================================================================
# Integrated R Data Representation Framework - Smart Agriculture (External)
# TASK 7: Design an Object-Oriented Farm/Crop Model Using R Classes (S3)
# TASK 8: Develop a Reusable R Function Library for the Agriculture Framework
# ==============================================================================

# ------------------------------------------------------------------------------
# TASK 7: Object-Oriented Farm/Crop Model Using R S3 Classes
# ------------------------------------------------------------------------------
cat("=== TASK 7: S3 OBJECT-ORIENTED FARM/CROP MODEL ===\n\n")

# Constructor for S3 class "CropPlot" with validation
create_crop_plot <- function(plot_id, farm, crop, area_ha,
                             moisture, temp_c, yield_t_ha) {
  stopifnot(area_ha > 0, moisture >= 0, moisture <= 100)
  obj <- list(
    plot_id    = plot_id,
    farm       = farm,
    crop       = crop,
    area_ha    = area_ha,
    moisture   = moisture,
    temp_c     = temp_c,
    yield_t_ha = yield_t_ha
  )
  class(obj) <- "CropPlot"
  obj
}

# Custom S3 print() and summary() methods for CropPlot
print.CropPlot <- function(x, ...) {
  cat(sprintf("[%s] %s | %s | %.1f ha | Moist: %.1f%% | Temp: %.1f C | Yield: %.1f t/ha\n",
              x$plot_id, x$farm, x$crop, x$area_ha, x$moisture, x$temp_c, x$yield_t_ha))
}

summary.CropPlot <- function(object, ...) {
  total_tonnes <- object$area_ha * object$yield_t_ha
  status <- ifelse(object$moisture < 30, "IRRIGATION NEEDED", "HEALTHY")
  cat(sprintf("Summary [%s - %s]: Total Yield = %.2f tonnes | Status = %s\n",
              object$plot_id, object$crop, total_tonnes, status))
}

# Custom generic function & S3 method
needs_irrigation <- function(x, threshold = 30) UseMethod("needs_irrigation")
needs_irrigation.CropPlot <- function(x, threshold = 30) x$moisture < threshold

# Container S3 class "FarmPortfolio"
create_portfolio <- function(name, plots) {
  obj <- list(name = name, plots = plots)
  class(obj) <- "FarmPortfolio"
  obj
}

print.FarmPortfolio <- function(x, ...) {
  cat(sprintf("Farm Portfolio: %s (%d plots)\n", x$name, length(x$plots)))
  for (p in x$plots) print(p)
}

# Create CropPlot objects and portfolio
p1 <- create_crop_plot("P101", "Farm_A", "Wheat", 4.5, 27.5, 31.2, 4.0)
p2 <- create_crop_plot("P102", "Farm_B", "Rice",  6.0, 41.0, 27.8, 4.8)
p3 <- create_crop_plot("P103", "Farm_C", "Maize", 3.2, 23.4, 34.1, 5.2)

portfolio <- create_portfolio("GreenValley Hub", list(p1, p2, p3))
print(portfolio)

cat("\nObject Summary & Method Dispatch:\n")
summary(p1)
summary(p2)
summary(p3)
cat("Class of p1:", class(p1), "| Inherits CropPlot?", inherits(p1, "CropPlot"), "\n")
cat("Irrigation check (p1, p2, p3):",
    needs_irrigation(p1), needs_irrigation(p2), needs_irrigation(p3), "\n")

# ------------------------------------------------------------------------------
# TASK 8: Reusable R Function Library for the Agriculture Framework
# ------------------------------------------------------------------------------
cat("\n=== TASK 8: REUSABLE AGRICULTURE FUNCTION LIBRARY ===\n\n")

# Helper 1: Vectorized total harvest calculation (tonnes)
calc_total_yield <- function(area_ha, yield_t_ha) round(area_ha * yield_t_ha, 2)

# Helper 2: Soil moisture classification
classify_moisture <- function(moisture_pct) {
  ifelse(moisture_pct < 30, "Dry",
         ifelse(moisture_pct <= 40, "Optimal", "Wet"))
}

# Helper 3: Revenue estimation with default price per tonne (USD)
estimate_revenue <- function(tonnes, price_per_tonne = 260) round(tonnes * price_per_tonne, 2)

# Helper 4: Rule-based environmental alert flagging
flag_alerts <- function(df, min_moisture = 30, max_temp = 33) {
  both <- df$Moisture < min_moisture & df$Temp_C > max_temp
  df$Alert <- ifelse(both, "Irrigation + Heat",
              ifelse(df$Moisture < min_moisture, "Irrigation",
              ifelse(df$Temp_C > max_temp, "Heat", "None")))
  df
}

# Helper 5: End-to-end reusable farm report generator
generate_farm_report <- function(df, prices) {
  df$Tonnes   <- calc_total_yield(df$Area_ha, df$Yield_t_ha)
  df$Moisture_Status <- classify_moisture(df$Moisture)
  df$Est_Revenue <- estimate_revenue(df$Tonnes, prices[df$Crop])
  df <- flag_alerts(df)
  list(
    report_table   = df,
    total_area     = sum(df$Area_ha),
    total_tonnes   = sum(df$Tonnes),
    total_revenue  = sum(df$Est_Revenue),
    flagged_count  = sum(df$Alert != "None")
  )
}

# Convert Task 7 portfolio into a data frame and run the reusable library
plots_df <- data.frame(
  Plot_ID    = sapply(portfolio$plots, `[[`, "plot_id"),
  Farm       = sapply(portfolio$plots, `[[`, "farm"),
  Crop       = sapply(portfolio$plots, `[[`, "crop"),
  Area_ha    = sapply(portfolio$plots, `[[`, "area_ha"),
  Moisture   = sapply(portfolio$plots, `[[`, "moisture"),
  Temp_C     = sapply(portfolio$plots, `[[`, "temp_c"),
  Yield_t_ha = sapply(portfolio$plots, `[[`, "yield_t_ha"),
  stringsAsFactors = FALSE
)

crop_prices <- c(Wheat = 250, Rice = 320, Maize = 210)
report <- generate_farm_report(plots_df, crop_prices)

cat("Generated Farm Report Table:\n")
print(report$report_table[, c("Plot_ID", "Crop", "Tonnes", "Moisture_Status",
                              "Est_Revenue", "Alert")])
cat(sprintf("\nKPI Totals | Area: %.1f ha | Harvest: %.2f t | Revenue: $%.2f | Alerts: %d\n",
            report$total_area, report$total_tonnes,
            report$total_revenue, report$flagged_count))
