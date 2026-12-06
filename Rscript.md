# UAS-METOPEN
UAS METOPEN RSTUDIO SCRIPT AND PROJECT
this script was generated using Gemini AI and verified by a human

# ==============================================================================
# 1. Install & Load Required Packages
# ==============================================================================
packages <- c("tidyverse", "car", "emmeans", "ggpubr")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])

library(tidyverse)
library(car)
library(emmeans)
library(ggpubr)

# ==============================================================================
# 2. Import & Clean the Dataset
# ==============================================================================
file_path <- "2026_Final exam dataset.csv"

raw_lines <- readLines(file_path, warn = FALSE, encoding = "latin1")

# Keep only valid data rows (starting with Block,Randomized_position,T...)
data_lines <- raw_lines[grepl("^\\d+,\\d+,T\\d+,", trimws(raw_lines))]
data_lines <- gsub("\\\\_", "_", trimws(data_lines))

header <- paste(
  "Block", "Randomized_position", "Plant_ID",
  "Fertilizer_code", "NPK_g_plant", "Watering_code",
  "Watering_frequency", "Leaf_area_cm2",
  sep = ","
)

df <- read.csv(
  text = paste(c(header, data_lines), collapse = "\n"),
  stringsAsFactors = FALSE
) %>%
  distinct(Plant_ID, .keep_all = TRUE) %>%
  mutate(
    Block = factor(Block),
    Randomized_position = as.integer(Randomized_position),
    Fertilizer_code = factor(Fertilizer_code, levels = c("A1", "A2", "A3")),
    NPK_g_plant = factor(NPK_g_plant, levels = c(0, 2, 4)),
    Fert_label = factor(
      paste0(Fertilizer_code, " (", NPK_g_plant, " g)"),
      levels = c("A1 (0 g)", "A2 (2 g)", "A3 (4 g)")
    ),
    Watering_code = factor(Watering_code, levels = c("B1", "B2")),
    Watering_frequency = factor(Watering_frequency, levels = c("Once/day", "Twice/day")),
    Leaf_area_cm2 = as.numeric(Leaf_area_cm2)
  )

# Verify experimental layout (should be 60 rows, 1 per block x fertilizer x watering)
glimpse(df)
print(ftable(xtabs(~ Block + Fertilizer_code + Watering_frequency, data = df)))

# ==============================================================================
# 3. Descriptive Statistics
# ==============================================================================
overall_summary <- df %>%
  summarise(
    n = n(),
    mean = mean(Leaf_area_cm2),
    sd = sd(Leaf_area_cm2),
    median = median(Leaf_area_cm2),
    min = min(Leaf_area_cm2),
    max = max(Leaf_area_cm2)
  )
print(overall_summary)

trt_summary <- df %>%
  group_by(Fert_label, Watering_frequency) %>%
  summarise(
    n = n(),
    mean = mean(Leaf_area_cm2),
    sd = sd(Leaf_area_cm2),
    se = sd / sqrt(n),
    median = median(Leaf_area_cm2),
    .groups = "drop"
  )
print(trt_summary)

# ==============================================================================
# 4. Fit Factorial RCBD ANOVA & Check Assumptions
# ==============================================================================
# Fixed-block Factorial RCBD model:
anova_model <- aov(Leaf_area_cm2 ~ Block + Fert_label * Watering_frequency, data = df)

# Type II ANOVA table (recommended when testing main effects alongside interactions)
anova_table <- Anova(anova_model, type = 2)
print(anova_table)

# Assumption 1: Normality of residuals (Shapiro-Wilk test + Q-Q plot)
shapiro_res <- shapiro.test(residuals(anova_model))
print(shapiro_res)

# Assumption 2: Homogeneity of variances across the 6 treatment combinations (Levene's test)
levene_res <- leveneTest(Leaf_area_cm2 ~ Fert_label * Watering_frequency, data = df)
print(levene_res)

# Diagnostic plots
par(mfrow = c(1, 2))
plot(anova_model, which = 1) # Residuals vs Fitted
plot(anova_model, which = 2) # Normal Q-Q
par(mfrow = c(1, 1))

# ==============================================================================
# 5. Post-Hoc Comparisons (Estimated Marginal Means)
# ==============================================================================
# If interaction is significant, compare watering within each fertilizer & vice versa:
emm_interaction <- emmeans(anova_model, ~ Watering_frequency | Fert_label)
print(pairs(emm_interaction, adjust = "tukey"))

emm_fert_by_water <- emmeans(anova_model, ~ Fert_label | Watering_frequency)
print(pairs(emm_fert_by_water, adjust = "tukey"))

# Main effects (if interaction is non-significant):
print(pairs(emmeans(anova_model, ~ Fert_label), adjust = "tukey"))
print(pairs(emmeans(anova_model, ~ Watering_frequency), adjust = "tukey"))

# ==============================================================================
# 6. Visualizations (Interaction Plot + Box/Jitter Distribution)
# ==============================================================================
p_interaction <- ggplot(
  trt_summary,
  aes(x = Fert_label, y = mean, group = Watering_frequency, color = Watering_frequency)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    width = 0.12,
    linewidth = 0.8
  ) +
  labs(
    title = "Interaction Plot: Mean Leaf Area (± SE)",
    subtitle = "3x2 Factorial RCBD across 10 Blocks",
    x = "Fertilizer Treatment (NPK g/plant)",
    y = expression("Leaf Area (cm"^2*")"),
    color = "Watering Frequency"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

p_dist <- ggplot(
  df,
  aes(x = Fert_label, y = Leaf_area_cm2, fill = Watering_frequency)
) +
  geom_boxplot(alpha = 0.75, outlier.shape = NA, position = position_dodge(width = 0.8)) +
  geom_jitter(
    aes(color = Watering_frequency),
    position = position_jitterdodge(jitter.width = 0.12, dodge.width = 0.8),
    alpha = 0.65,
    size = 1.8
  ) +
  labs(
    title = "Leaf Area Distribution by Treatment Combination",
    x = "Fertilizer Treatment (NPK g/plant)",
    y = expression("Leaf Area (cm"^2*")"),
    fill = "Watering Frequency",
    color = "Watering Frequency"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

combined_plot <- ggarrange(p_interaction, p_dist, ncol = 2, common.legend = TRUE, legend = "top")
print(combined_plot)

# Save high-resolution figure
ggsave("leaf_area_rcbd_analysis.png", combined_plot, width = 12, height = 5.5, dpi = 300)
