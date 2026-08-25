# ==============================================================================
# Title: Q-Change Driver Visualization (Dual Y-Axis)
# Description: Generates publication-ready 600 dpi TIFF with dual Y-axes
# ==============================================================================

# 1. Install and load necessary packages
# ==============================================================================
required_packages <- c("ggplot2", "dplyr", "readr", "scales")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

library(ggplot2)
library(dplyr)
library(readr)
library(scales)

# 2. Load and Prepare Data
# ==============================================================================
data <- read_csv("Qchange_SDCv1_2020_SCDv2_2020_20260811.csv")

df_clean <- data %>%
  filter(Direction != "Mean_Overall") %>%
  mutate(
    Direction = factor(Direction, 
                       levels = c("Upgrade", "Downgrade"),
                       labels = c("Upgrade", "Downgrade")),
    
    Driver_Variable = factor(Driver_Variable,
                             levels = c("Q1raw", "Q2raw", "Q3raw", "Q4raw", "Q5raw"),
                             labels = c("Q1\nSagebrush", 
                                        "Q2\nPerr. Herb.", 
                                        "Q3\nAnn. Herb.", 
                                        "Q4\nHuman Mod.", 
                                        "Q5\nTree")),
    
    Total_Acres_Millions = Total_Acres / 1e6
  )

# Calculate exact scaling factor between Percentage (%) and Million Acres
total_upgrade_acres <- sum(df_clean$Total_Acres_Millions[df_clean$Direction == "Upgrade"])
total_downgrade_acres <- sum(df_clean$Total_Acres_Millions[df_clean$Direction == "Downgrade"])
scale_factor <- mean(c(total_upgrade_acres, total_downgrade_acres)) / 100

custom_colors <- c("Upgrade" = "#66c2a5", 
                   "Downgrade" = "#fc8d62")

# 3. Base Publication Theme
# ==============================================================================
theme_pub <- theme_classic(base_size = 14) +
  theme(
    axis.text = element_text(color = "black"),
    axis.title = element_text(face = "bold"),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y.left = element_text(margin = margin(r = 10)),
    axis.title.y.right = element_text(margin = margin(l = 10)),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),   
    legend.text = element_text(size = 12)
    # panel.grid.major.y = element_line(color = "gray90", linetype = "dashed")
  )

# 4. Generate Dual Y-Axis Plot
# ==============================================================================
p_dual <- ggplot(df_clean, aes(x = Driver_Variable, y = Percentage, fill = Direction)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), color = "black", width = 0.7) +
  scale_fill_manual(values = custom_colors) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05)),
    sec.axis = sec_axis(
      trans = ~ . * scale_factor,
      name = "Area (Million Acres)",
      labels = label_number(accuracy = 0.1)
    )
  ) +
  labs(
    x = "Primary Driver of Class Change",
    y = "Proportion of Area (%), by Category",
    fill = "Category"
  ) +
  theme_pub

# 5. Export
# ==============================================================================
ggsave(
  filename = "Qchange_Drivers_20260811.tif",
  plot = p_dual,
  device = "tiff",
  width = 8,
  height = 6,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)
