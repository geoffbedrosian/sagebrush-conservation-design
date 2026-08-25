# Install necessary packages if you don't have them
# install.packages("ggplot2")
# install.packages("dplyr")
# install.packages("tidyr")
# install.packages("scales")

# Load the libraries
library(here)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales) # Required for the squish function

# Read the data from the CSV file
# bias_data <- read.csv("SCD_Mean_Bias_L3_Eco_Dissolved_20260707.csv")

#Using AIM low cover only
bias_data <- read.csv("SCD_Mean_Bias_L3_Eco_Dissolved_LTE25_20260713v2.csv")


# --- Data Cleaning and Reshaping ---
bias_long <- bias_data %>%
  # Extract one sample size column to use for filtering and labeling
  mutate(n_sample = SampleSize_Annual_Ens1) %>%
  # Remove ecoregions with a sample size < 10
  filter(n_sample >= 10) %>%
  # Append the sample size to the ecoregion name on a new line using \n
  mutate(Ecoregion_L3 = paste0(Ecoregion_L3, "\n(n = ", n_sample, ")")) %>%
  # Drop unnecessary columns (metadata and the extra sample size columns)
  select(-any_of(c("system.index", "system:index", ".geo")), -starts_with("SampleSize_"), -n_sample) %>%
  # Pivot the bias columns
  pivot_longer(
    cols = starts_with("Bias_"),
    names_to = "BiasMetric",
    values_to = "Mean_Bias"
  ) %>%
  # Remove rows where bias is NA
  filter(!is.na(Mean_Bias)) %>%
  # Separate the BiasMetric column into Group and Model
  separate(BiasMetric, into = c("Junk", "Group", "Model"), sep = "_") %>%
  select(-Junk)

# --- Set Factors to Enforce Order and Custom Labels ---
bias_long$Model <- factor(bias_long$Model, levels = c("RAP", "RCMAP", "Ens1", "Ens2"))
bias_long$Group <- factor(
  bias_long$Group, 
  levels = c("Sage", "Annual", "Peren", "Tree"),
  labels = c("Sagebrush", "Annual Herb.", "Perennial Herb.", "Tree")
)

# --- Custom Labeling Function ---
# This function returns a label for -5, 0, and 5, and an empty string for all other breaks.
custom_labels <- function(breaks) {
  ifelse(breaks %in% c(-5, 0, 5), as.character(breaks), "")
}

# --- Create the Publication-Ready Popsicle Chart ---
p <- ggplot(bias_long, aes(x = Model, y = Mean_Bias, color = Model)) +
  # Slimmed down the "stick" line width
  geom_segment(aes(x = Model, xend = Model, y = 0, yend = Mean_Bias), linewidth = 0.5) +
  # Reduced point size
  geom_point(size = 2, aes(color = Model)) +
  # Add a horizontal line at 0
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray60", linewidth = 0.3) +
  # Apply the requested color palette
  scale_color_manual(values = c('#e41a1c', '#377eb8', '#4daf4a', '#984ea3')) +
  
  # Use the custom function for labels
  scale_y_continuous(
    limits = c(-5, 5), 
    oob = scales::squish, 
    breaks = seq(-5, 5, by = 1),
    labels = custom_labels
  ) +
  
  coord_flip() +
  facet_grid(Ecoregion_L3 ~ Group, scales = "free_y", space = "free_y") +
  
  # Base theme utilizing 8pt font
  theme_bw(base_size = 8) + 
  theme(
    # Clean up facet header blocks
    strip.text.y = element_text(angle = 0, hjust = 0, size = 6.5, face = "bold"),
    strip.text.x = element_text(size = 7.5, face = "bold"),
    strip.background = element_rect(fill = "gray95", color = "gray80"),
    
    # Gridline and panel cleanup
    panel.grid.minor = element_blank(),
    panel.spacing = unit(0.15, "lines"), 
    
    # Tilted model labels
    axis.text.y = element_text(angle = -25, hjust = .40, vjust = 0.5, size = 6.5),
    axis.text.x = element_text(size = 6.5),
    axis.title = element_text(size = 8, face = "bold"),
    
    legend.position = "none"
  ) +
  labs(
    x = "Model",
    y = "Mean Bias (%)"
  )

# --- Display the Plot ---
print(p)

# --- Export to High-Resolution PNG for Journals ---
ggsave(
  filename = "Eco3_Mean_Bias_LTE25_20260713.png", 
  plot = p, 
  dpi = 600, 
  width = 7, 
  height = 8, 
  units = "in", 
  bg = "white"
)

print("Final plot saved as SCD_Mean_Bias_Journal_Figure_Final.png")
