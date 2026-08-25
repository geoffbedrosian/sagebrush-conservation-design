# Title: SCDv2 AIM Validation
# Author: Geoffrey Bedrosian geoffrey_bedrosian@fws.gov
# Date: July 6, 2026
# Description: Using the AIM field measurements of percent cover (first hit measurements) 
#to represent ground “truth,” we evaluated the four models using bias, r2, and RMSE calculated 
#The statistics were joined to the AIM points spatial data for further analysis in GEE.

# ==========================================
# 1. SETUP & DATA INGESTION
# ==========================================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, yardstick, patchwork, scales, RColorBrewer)

# Load raw datasets
aim_field_raw <- read_csv("AIM_independent_points_indicators_2026-05-01.csv")
rs_extract_raw <- read_csv("AIM_SCD_Validation_20260610.csv")

# ==========================================
# 2. DATA PREPARATION
# ==========================================
analysis_df <- aim_field_raw %>%
  mutate(
    AFG_FH  = coalesce(FH_AnnGraminoidCover, 0) + coalesce(FH_AnnForbCover, 0),
    # PFG_FH  = coalesce(FH_PerenGraminoidCover, 0) + coalesce(FH_PerenForbGraminoidCover, 0) +
    #   coalesce(FH_PerenForbCover, 0),
    PFG_FH  = coalesce(FH_PerenForbGraminoidCover, 0),
    SAGE_FH = coalesce(FH_SagebrushCover, 0),
    TREE_FH = coalesce(FH_TreeCover, 0)
  ) %>%
  select(PrimaryKey, AFG_FH, PFG_FH, SAGE_FH, TREE_FH) %>%
  inner_join(rs_extract_raw, by = "PrimaryKey") %>%
  filter(if_all(contains("_RAP") | contains("_RCMAP") | contains("_Ens"), ~ . > -9000))

# ==========================================
# 3. STATISTICAL SUMMARY & EXPORT
# ==========================================
calc_metrics <- function(df, truth_col, model_col, model_name, component_name) {
  clean_df <- df %>% filter(!is.na(!!sym(truth_col)), !is.na(!!sym(model_col)))
  truth_vals <- clean_df[[truth_col]]
  model_vals <- clean_df[[model_col]]
  
  tibble(
    Model = model_name,
    Component = component_name,
    Bias = round(mean(model_vals - truth_vals), 2),
    R_Squared = round(cor(truth_vals, model_vals)^2, 3),
    RMSE = round(sqrt(mean((model_vals - truth_vals)^2)), 2),
    MAE = round(mean(abs(model_vals - truth_vals)), 2)
  )
}

groups <- list(
  "Sagebrush"  = list(truth = "SAGE_FH", prefix = "Sage"),
  "Annuals"    = list(truth = "AFG_FH",  prefix = "Annual"),
  "Perennials" = list(truth = "PFG_FH",  prefix = "Perennial"),
  "Trees"      = list(truth = "TREE_FH", prefix = "Tree")
)

# A. Export Full Accuracy Summary
accuracy_summary <- map_df(names(groups), function(name) {
  g <- groups[[name]]
  bind_rows(
    calc_metrics(analysis_df, g$truth, paste0(g$prefix, "_RAP"), "RAP", name),
    calc_metrics(analysis_df, g$truth, paste0(g$prefix, "_RCMAP"), "RCMAP", name),
    calc_metrics(analysis_df, g$truth, paste0(g$prefix, "_Ens1_Arith"), "Ens1", name),
    calc_metrics(analysis_df, g$truth, paste0(g$prefix, "_Ens2_Geom"), "Ens2", name)
  )
})
write_csv(accuracy_summary, "AIM_Reserve_FH_Accuracy_Summary_SCD_20260706.csv")

# B. Export Low Cover (<=25%) Accuracy Summary
low_cover_summary <- map_df(names(groups), function(name) {
  g <- groups[[name]]
  filtered_data <- analysis_df %>% filter(!!sym(g$truth) <= 25)
  bind_rows(
    calc_metrics(filtered_data, g$truth, paste0(g$prefix, "_RAP"), "RAP", name),
    calc_metrics(filtered_data, g$truth, paste0(g$prefix, "_RCMAP"), "RCMAP", name),
    calc_metrics(filtered_data, g$truth, paste0(g$prefix, "_Ens1_Arith"), "Ens1", name),
    calc_metrics(filtered_data, g$truth, paste0(g$prefix, "_Ens2_Geom"), "Ens2", name)
  )
})
write_csv(low_cover_summary, "AIM_Reserve_LowCover_Accuracy_Summary_SCD_20260706.csv")

# ==========================================
# 4. VISUALIZATION HELPERS
# ==========================================
# MODIFIED: Added MAE calculation and an annotation layer for it in the plot.
plot_val <- function(df, x_col, y_col, title, palette_name, x_max = 100) {
  if(nrow(df) < 2) return(ggplot() + theme_void() + labs(title = "Insufficient Data"))
  
  plot_df <- df %>% filter(!is.na(!!sym(x_col)), !is.na(!!sym(y_col)))
  bias_val <- round(mean(plot_df[[y_col]] - plot_df[[x_col]]), 2)
  r2_val   <- round(cor(plot_df[[x_col]], plot_df[[y_col]])^2, 2)
  rmse_val <- round(sqrt(mean((plot_df[[y_col]] - plot_df[[x_col]])^2)), 1)
  mae_val  <- round(mean(abs(plot_df[[y_col]] - plot_df[[x_col]])), 1)
  
  ggplot(plot_df, aes(x = .data[[x_col]], y = .data[[y_col]])) +
    geom_bin2d(bins = 45) +
    scale_fill_distiller(palette = palette_name, direction = 1, guide = "none") +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey40") +
    geom_smooth(method = "lm", color = "red", se = FALSE, linewidth = 0.6) +
    theme_bw(base_size = 9) +
    labs(title = title, x = "AIM Vegetation Cover (%)", y = "Model Vegetation Cover (%)") +
    coord_cartesian(xlim = c(0, x_max), ylim = c(0, x_max)) +
    # Formatting: Bold Bias, followed by R2, RMSE, and MAE
    annotate("text", x = (x_max * 0.05), y = (x_max * 0.92), label = paste0("Bias: ", bias_val), size = 3, fontface = "bold", hjust = 0) +
    annotate("text", x = (x_max * 0.05), y = (x_max * 0.84), label = paste0("R² = ", r2_val), size = 2.5, hjust = 0) +
    annotate("text", x = (x_max * 0.05), y = (x_max * 0.76), label = paste0("RMSE = ", rmse_val, "%"), size = 2.5, hjust = 0) +
    annotate("text", x = (x_max * 0.05), y = (x_max * 0.68), label = paste0("MAE = ", mae_val, "%"), size = 2.5, hjust = 0)
}

make_row <- function(df, group_info, name, palette, x_lim = 100) {
  p1 <- plot_val(df, group_info$truth, paste0(group_info$prefix, "_RAP"), paste("RAPs2:", name), palette, x_lim)
  p2 <- plot_val(df, group_info$truth, paste0(group_info$prefix, "_RCMAP"), paste("RCMAPv8:", name), palette, x_lim)
  p3 <- plot_val(df, group_info$truth, paste0(group_info$prefix, "_Ens1_Arith"), paste("Arithmetic Mean:", name), palette, x_lim)
  p4 <- plot_val(df, group_info$truth, paste0(group_info$prefix, "_Ens2_Geom"), paste("Geometric Mean:", name), palette, x_lim)
  return(p1 + p2 + p3 + p4)
}

# ==========================================
# 5. GENERATE PLOT GROUPS
# ==========================================
# --- GROUP A: SAGEBRUSH & ANNUALS ---
row1 <- make_row(analysis_df, groups$Sagebrush, "Sagebrush", "Blues")
row2 <- make_row(analysis_df, groups$Annuals, "Annual Herbaceous", "Oranges")
layout_a <- (row1 / row2) + plot_annotation(
  title = "AIM Reserve Field Data 2018-2025 Masked to SCD",
  subtitle = "Sagebrush & Annuals | Ens1 (Arithmetic) vs Ens2 (Geometric)"
)
ggsave("Validation_Sage_Annual_20260706.png", layout_a, width = 7.5, height = 8, dpi = 600)

# --- GROUP B: PERENNIALS & TREES ---
row3 <- make_row(analysis_df, groups$Perennials, "Perennial Herbaceous", "Greens")
row4 <- make_row(analysis_df, groups$Trees, "Tree", "Purples")
layout_b <- (row3 / row4)+ plot_annotation(
  title = "AIM Reserve Field Data 2018-2025 Masked to SCD",
  subtitle = "Perennials & Trees | Ens1 (Arithmetic) vs Ens2 (Geometric)"
)
ggsave("Validation_Peren_Tree_20260706.png", layout_b, width = 7.5, height = 8, dpi = 600)

# --- LOW COVER SENSITIVITY ---
lrow1 <- make_row(filter(analysis_df, SAGE_FH <= 25), groups$Sagebrush, "Sagebrush", "Blues", 25)
lrow2 <- make_row(filter(analysis_df, AFG_FH <= 25), groups$Annuals, "Annual Herbaceous", "Oranges", 25)
lrow3 <- make_row(filter(analysis_df, PFG_FH <= 25), groups$Perennials, "Perennial Herbaceous", "Greens", 25)
lrow4 <- make_row(filter(analysis_df, TREE_FH <= 25), groups$Trees, "Tree", "Purples", 25)

# Export as two separate 8-panel files for consistency
low_layout_a <- (lrow1 / lrow2) + plot_annotation(
  title = "AIM Reserve Field Data 2018-2025 Masked to SCD",
  subtitle = "Low Cover  (Field Data <= 25%): Sage & Annuals"
)
low_layout_b <- (lrow3 / lrow4) + plot_annotation(
  title = "AIM Reserve Field Data 2018-2025 Masked to SCD",
  subtitle = "Low Cover  (Field Data <= 25%): Perennials & Trees"
)
ggsave("LowCover_Sage_Annual_20260706.png", low_layout_a, width = 7.5, height = 8, dpi = 600)
ggsave("LowCover_Peren_Tree_20260706.png", low_layout_b, width = 7.5, height = 8, dpi = 600)

cat("✓ Pipeline complete. Summaries and Plot Groups exported to CSV and PNG.\n")

# ==========================================
# 7. EXPORT PLOT-LEVEL BIAS FOR SPATIAL JOIN
# ==========================================
# Calculate individual plot bias (Model Prediction - Field Truth)
plot_level_bias <- analysis_df %>%
  mutate(
    # --- Sagebrush Biases ---
    Bias_Sage_RAP   = Sage_RAP - SAGE_FH,
    Bias_Sage_RCMAP = Sage_RCMAP - SAGE_FH,
    Bias_Sage_Ens1  = Sage_Ens1_Arith - SAGE_FH,
    Bias_Sage_Ens2  = Sage_Ens2_Geom - SAGE_FH,
    
    # --- Annuals Biases ---
    Bias_Annual_RAP   = Annual_RAP - AFG_FH,
    Bias_Annual_RCMAP = Annual_RCMAP - AFG_FH,
    Bias_Annual_Ens1  = Annual_Ens1_Arith - AFG_FH,
    Bias_Annual_Ens2  = Annual_Ens2_Geom - AFG_FH,
    
    # --- Perennials Biases ---
    Bias_Peren_RAP    = Perennial_RAP - PFG_FH,
    Bias_Peren_RCMAP  = Perennial_RCMAP - PFG_FH,
    Bias_Peren_Ens1   = Perennial_Ens1_Arith - PFG_FH,
    Bias_Peren_Ens2   = Perennial_Ens2_Geom - PFG_FH,
    
    # --- Trees Biases ---
    Bias_Tree_RAP     = Tree_RAP - TREE_FH,
    Bias_Tree_RCMAP   = Tree_RCMAP - TREE_FH,
    Bias_Tree_Ens1    = Tree_Ens1_Arith - TREE_FH,
    Bias_Tree_Ens2    = Tree_Ens2_Geom - TREE_FH
  ) %>%
  # Isolate the join key and the newly calculated bias metrics
  select(PrimaryKey, starts_with("Bias_"))

# Export the spatial join table
write_csv(plot_level_bias, "AIM_Reserve_SpatialJoin_Bias_SCD_20260706.csv")
cat("✓ Plot-level spatial bias data exported successfully.\n")

# ==========================================
# 8. JOIN BIAS DATA TO ORIGINAL FIELD DATA
# ==========================================
# Join the bias metrics back to the original field data for spatial mapping
# Using left_join preserves all original field attributes (Lat/Long, etc.)
aim_field_spatial_bias <- aim_field_raw %>%
  left_join(plot_level_bias, by = "PrimaryKey")

# Export the final combined dataset
write_csv(aim_field_spatial_bias, "AIM_Field_Spatial_Bias_Join_2026_20260706.csv")
cat("✓ Joint spatial dataset created. This file contains both original field attributes and model bias metrics.\n")
