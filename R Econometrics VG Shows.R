# Project: Cross-Media Synergies Analysis
# Author: Julien GAMEIRO
# Course: Econometrics

# --- 1. Libraries ---
library(ggplot2)
library(dplyr)
library(stargazer)
library(scales)

# ==============================================================================
# PART A: MAIN ANALYSIS - FALLOUT 4 (TRIPLE DiD)
# ==============================================================================

# --- Data Preparation ---
df_main <- read.csv("fallout_skyrim_data.csv")
df_main$Date <- as.Date(df_main$Date)
df_main$log_Players <- log(df_main$Players_Peak)

# --- Figure 1: Trends Visualization ---
plot_ddd <- ggplot(df_main, aes(x = Date, y = Players_Peak, color = Game_Name)) +
  geom_line(linewidth = 1) +
  
  # Facet by Year (Placebo vs Treatment) with independent scales
  facet_wrap(~ Year2024, scales = "free", ncol = 2,
             labeller = as_labeller(c(`0` = "2023 (Placebo)", `1` = "2024 (Treatment)"))) +
  
  # Intervention dates
  geom_vline(data = filter(df_main, Year2024 == 0), aes(xintercept = as.Date("2023-04-10")), 
             linetype="dashed", color="grey40") +
  geom_vline(data = filter(df_main, Year2024 == 1), aes(xintercept = as.Date("2024-04-10")), 
             linetype="dashed", color="red") +
  
  # Formatting
  scale_color_manual(values = c("Fallout 4" = "#005cc5", "Skyrim" = "#d95f02")) +
  scale_x_date(date_labels = "%d %b", date_breaks = "3 weeks") + 
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  
  # Labels
  labs(title = "Figure 1: Impact of TV Series on Fallout 4 Player Activity",
       subtitle = "Comparison of Daily Peaks: 2023 (Baseline) vs 2024 (Series Release)",
       y = "Concurrent Players (Peak)",
       x = NULL, color = NULL) +
  
  theme_minimal() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(size = 11, face = "bold"),
    plot.title = element_text(face = "bold", size = 13),
    axis.text.x = element_text(hjust = 0.5),
    panel.grid.minor = element_blank()
  )

# Export Figure 1
print(plot_ddd)
ggsave("fallout_graph.png", plot = plot_ddd, width = 10, height = 5, dpi = 300)

# --- Regression Model (DDD) ---
ddd_model <- lm(log_Players ~ Treat * Post * Year2024, data = df_main)


# ==============================================================================
# PART B: ROBUSTNESS CHECK - CYBERPUNK 2077 (SIMPLE DiD)
# ==============================================================================

# --- Data Preparation ---
df_check <- read.csv("cyberpunk_witcher_data.csv")
df_check$Date <- as.Date(df_check$Date)
df_check$log_Players <- log(df_check$Players_Peak)

# --- Figure 2: Trends Visualization ---
plot_did <- ggplot(df_check, aes(x = Date, y = Players_Peak, color = Game_Name)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = as.Date("2022-09-13"), linetype="dashed", color="black") +
  annotate("text", x = as.Date("2022-09-13"), y = 120000, label = "Anime Release", vjust = -1, size=3.5) +
  
  # Formatting
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  scale_x_date(date_labels = "%d %b") +
  
  # Labels
  labs(title = "Figure 2: Robustness Check - Cyberpunk 2077 Case",
       subtitle = "Simple DiD around 'Edgerunners' Release (Sept 13, 2022)",
       y = "Daily Peak Players", x = NULL, color = NULL) +
  
  theme_minimal() +
  theme(legend.position = "bottom")

# Export Figure 2
print(plot_did)
ggsave("cyberpunk_graph.png", plot = plot_did, width = 8, height = 5, dpi = 300)

# --- Regression Model (DiD) ---
did_model <- lm(log_Players ~ Treat * Post, data = df_check)


# ==============================================================================
# PART C: RESULTS OUTPUT
# ==============================================================================

stargazer(ddd_model, did_model, type = "text",
          title = "Regression Results: Causal Impact of TV Adaptations",
          column.labels = c("Main Analysis (Fallout DDD)", "Robustness (Cyberpunk DiD)"),
          covariate.labels = c("Treat", "Post", "Year (2024)", 
                               "Treat x Post", "Treat x Year", "Post x Year", 
                               "ATT (Effect of Interest)"),
          dep.var.labels = "Log(Daily Players)",
          keep.stat = c("n", "rsq", "adj.rsq", "f"))

