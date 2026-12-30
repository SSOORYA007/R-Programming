# ==============================================================================
# Integrated R Data Representation Framework - Smart Agriculture (External)
# TASK 10: Evidence-Based Scalability and Maintainability Evaluation
# ==============================================================================
set.seed(42)
options(scipen = 999)

cat("=== TASK 10: SCALABILITY & MAINTAINABILITY EVALUATION ===\n\n")

# Helper: measure average elapsed time in milliseconds over `reps` runs
time_ms <- function(expr, reps = 20) {
  q   <- substitute(expr)
  env <- parent.frame()
  times <- replicate(reps, system.time(eval(q, envir = env))[["elapsed"]])
  round(mean(times) * 1000, 2)
}

# Build synthetic smart-agriculture dataset for a given farm count
build_dataset <- function(n_farms, n_crops = 25, n_regions = 4) {
  crops   <- paste0("Crop_", sprintf("%02d", 1:n_crops))
  regions <- paste0("Region_", 1:n_regions)
  data.frame(
    Farm_ID  = paste0("F", sprintf("%06d", seq_len(n_farms))),
    Region   = factor(sample(regions, n_farms, replace = TRUE), levels = regions),
    Crop     = factor(sample(crops, n_farms, replace = TRUE), levels = crops),
    Area_ha  = runif(n_farms, 1.0, 20.0),
    Rate_t   = runif(n_farms, 2.5, 6.0),
    Moisture = runif(n_farms, 10.0, 60.0),
    stringsAsFactors = FALSE
  )
}

# Run benchmark suite on one dataset size
run_benchmark <- function(n_farms) {
  df <- build_dataset(n_farms)
  target_id <- df$Farm_ID[as.integer(n_farms * 0.8)]
  id_index  <- setNames(seq_len(n_farms), df$Farm_ID)

  # Op 1: Vectorized domain validation (area > 0 & moisture in [0, 100])
  t_val <- time_ms(sum(df$Area_ha > 0 & df$Moisture >= 0 & df$Moisture <= 100))

  # Op 2: Vectorized harvest yield calculation (Area * Rate)
  yld <- df$Area_ha * df$Rate_t
  t_yld <- time_ms(df$Area_ha * df$Rate_t)

  # Op 3a (Baseline): aggregate() grouped mean by Crop
  t_agg <- time_ms(aggregate(yld, by = list(df$Crop), FUN = mean))
  a_base <- aggregate(yld, by = list(Crop = df$Crop), FUN = mean)

  # Op 3b (Refined): vectorized rowsum() / tabulate()
  t_rowsum <- time_ms(rowsum(yld, df$Crop, reorder = TRUE) /
                      as.numeric(tabulate(df$Crop, nbins = nlevels(df$Crop))))
  a_opt <- as.numeric(rowsum(yld, df$Crop, reorder = TRUE) /
                      as.numeric(tabulate(df$Crop, nbins = nlevels(df$Crop))))
  exact_match <- isTRUE(all.equal(a_base$x, a_opt))

  # Op 4a (Baseline) vs Op 4b (Refined): linear scan vs named index lookup
  t_scan <- time_ms(which(df$Farm_ID == target_id), reps = 10)
  t_idx  <- time_ms(id_index[[target_id]], reps = 10)

  mem_mb <- round(as.numeric(object.size(df)) / (1024^2), 2)
  data.frame(
    Farms       = n_farms,
    Dims        = paste0(nrow(df), "x", ncol(df)),
    Mem_MB      = mem_mb,
    Validate_ms = t_val,
    Yield_ms    = t_yld,
    Agg_Base_ms = t_agg,
    Rowsum_ms   = t_rowsum,
    Scan_ms     = t_scan,
    Index_ms    = t_idx,
    Match_OK    = exact_match,
    stringsAsFactors = FALSE
  )
}

res_5k   <- run_benchmark(5000)
res_100k <- run_benchmark(100000)
bench_tbl <- rbind(res_5k, res_100k)

cat("Dataset & Timing Comparison (mean ms, 25 crops, 4 regions):\n")
print(bench_tbl)

# 3D Observation Array memory check (Farms x 3 Metrics x 4 Weeks)
arr_5k_mb   <- round((5000 * 3 * 4 * 8) / (1024^2), 2)
arr_100k_mb <- round((100000 * 3 * 4 * 8) / (1024^2), 2)
cat(sprintf("\n3D Array Footprint (Farms x 3 Metrics x 4 Wks): 5K=%.2f MB | 100K=%.2f MB\n",
            arr_5k_mb, arr_100k_mb))

# Compute measured refinement speedups at 100,000 farms
agg_speedup <- round(res_100k$Agg_Base_ms / max(res_100k$Rowsum_ms, 0.01), 1)
lkp_speedup <- round(res_100k$Scan_ms / max(res_100k$Index_ms, 0.01), 1)
cat(sprintf("\nRefinement 1 (100K): rowsum() is %.1fx faster than aggregate() (exact=%s)\n",
            agg_speedup, res_100k$Match_OK))
cat(sprintf("Refinement 2 (100K): index lookup is %.1fx faster than linear scan\n",
            lkp_speedup))

# Maintainability comparison table
maint_tbl <- data.frame(
  Aspect = c("Grouped Summary", "Single-Farm Lookup", "Observation Storage"),
  Before = c("aggregate() formula", "which(ID == x) scan", "In-memory nested list"),
  After  = c("rowsum() + tabulate()", "Named hash index", "Columnar DF / 3D array"),
  Benefit = c("Faster & simpler", "O(1) key access", "Predictable RAM scaling"),
  stringsAsFactors = FALSE
)
cat("\nArchitecture Refinement & Maintainability Summary:\n")
print(maint_tbl)

# Save two-panel scalability chart
chart_path <- "/Users/sooryas/.gemini/antigravity/brain/7ab2a521-19a0-4139-93d0-cc9f1bae39f0/scratch/t10_benchmark_chart.png"
png(chart_path, width = 1320, height = 560, res = 150, type = "quartz")
par(mfrow = c(1, 2), mar = c(4.6, 4.6, 3.1, 1.2), bg = "#FFFFFF")

# Panel 1: Execution Time (Baseline vs Refined, 5K vs 100K)
ops <- rbind(
  c(res_5k$Validate_ms, res_5k$Yield_ms, res_5k$Rowsum_ms,
    res_5k$Agg_Base_ms, res_5k$Index_ms, res_5k$Scan_ms),
  c(res_100k$Validate_ms, res_100k$Yield_ms, res_100k$Rowsum_ms,
    res_100k$Agg_Base_ms, res_100k$Index_ms, res_100k$Scan_ms)
)
bp <- barplot(ops, beside = TRUE, col = c("#3B82F6", "#1E3A8A"),
              names.arg = c("Valid.", "Yield", "rowsum\n(Ref.)",
                            "aggreg.\n(Base)", "Index\n(Ref.)", "Scan\n(Base)"),
              ylab = "Mean Time (ms)", main = "Operation Runtime: 5K vs 100K Farms",
              cex.main = 0.95, cex.names = 0.72, ylim = c(0, max(ops) * 1.28))
legend("topleft", legend = c("5,000 Farms", "100,000 Farms"),
       fill = c("#3B82F6", "#1E3A8A"), bty = "n", cex = 0.82)
text(bp, ops, labels = round(ops, 1), pos = 3, cex = 0.60, col = "#0F172A")

# Panel 2: Memory Footprint Comparison (Data Frame vs 3D Array)
mem_mat <- rbind(c(res_5k$Mem_MB, res_100k$Mem_MB),
                 c(arr_5k_mb, arr_100k_mb))
bp2 <- barplot(mem_mat, beside = TRUE, col = c("#276DC3", "#60A5FA"),
               names.arg = c("5,000 Farms", "100,000 Farms"),
               ylab = "Memory (MB)", main = "Memory Scaling: DF vs 3D Array",
               cex.main = 0.95, cex.names = 0.88, ylim = c(0, max(mem_mat) * 1.28))
legend("topleft", legend = c("Core Data Frame", "3D Array (3x4)"),
       fill = c("#276DC3", "#60A5FA"), bty = "n", cex = 0.82)
text(bp2, mem_mat, labels = paste0(mem_mat, " MB"), pos = 3, cex = 0.68, col = "#0F172A")

invisible(dev.off())
