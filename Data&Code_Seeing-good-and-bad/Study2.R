# -----------------------------
# 1. Load packages
# -----------------------------
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(afex)
library(car)
library(broom)
library(emmeans)
library(interactions)


# -----------------------------
# 2. Read data
# -----------------------------
data <- read_csv(
  "Study2_Data.csv",
  show_col_types = FALSE
)


# -----------------------------
# 3. Prepare Data for analysis
# -----------------------------
# Preregistered DV = last five looking time
data <- data %>%
  mutate(
    last5_LT = `2nd Video` + `3rd Video` + `4th Video` + `5th Video` + `6th Video`,
    
    Congruency = factor(Congruency, levels = c("Congruent", "Incongruent")),
    Interaction = factor(Interaction, levels = c("Hit", "Caress")),
    Subject = factor(Subject),
    Gender = factor(Gender, levels = c("female", "male"))
  )


# -----------------------------
# 4. DESCRIPTIVE STATISTICS
#    For Participants section
# -----------------------------

# One row per participant
participant_df <- data %>%
  distinct(Subject, Congruency, Gender, AgeDays, AgeMonths)

# Overall sample
overall_sample <- participant_df %>%
  summarise(
    N = n(),
    girls = sum(Gender == "female", na.rm = TRUE),
    boys = sum(Gender == "male", na.rm = TRUE),
    mean_age_days = mean(AgeDays, na.rm = TRUE),
    sd_age_days = sd(AgeDays, na.rm = TRUE),
    mean_age_months = mean(AgeMonths, na.rm = TRUE),
    sd_age_months = sd(AgeMonths, na.rm = TRUE)
  )

print(overall_sample)

# By condition
by_condition <- participant_df %>%
  group_by(Congruency) %>%
  summarise(
    N = n(),
    girls = sum(Gender == "female", na.rm = TRUE),
    boys = sum(Gender == "male", na.rm = TRUE),
    mean_age_days = mean(AgeDays, na.rm = TRUE),
    sd_age_days = sd(AgeDays, na.rm = TRUE),
    mean_age_months = mean(AgeMonths, na.rm = TRUE),
    sd_age_months = sd(AgeMonths, na.rm = TRUE),
    .groups = "drop"
  )

print(by_condition)

# -----------------------------
# 5. LOOKING-TIME DESCRIPTIVES
# -----------------------------

options(pillar.sigfig = 5)

# Means and SDs by Congruency x Interaction
lt_by_condition <- data %>%
  group_by(Congruency, Interaction) %>%
  summarise(
    N = n(),
    M = mean(last5_LT, na.rm = TRUE),
    SD = sd(last5_LT, na.rm = TRUE),
    .groups = "drop"
  )

print(lt_by_condition)

# Overall Hit vs Caress means
lt_overall <- data %>%
  group_by(Interaction) %>%
  summarise(
    N = n(),
    M = mean(last5_LT, na.rm = TRUE),
    SD = sd(last5_LT, na.rm = TRUE),
    .groups = "drop"
  )

print(lt_overall)


# -----------------------------
# 6. Preregistered analyses
#    Mixed ANOVA and planned comparisons
# -----------------------------

#ANOVA
anova_model <- aov_ez(
  id = "Subject",
  dv = "last5_LT",
  data = data,
  within = "Interaction",
  between = "Congruency",
  type = 3
)

anova_model
anova_table <- anova(anova_model)
print(anova_table)

# Log-transformed DV (non-preregistered robustness check)
data <- data %>%
  mutate(log_last5_LT = log(last5_LT))

# ANOVA on log-transformed LT (non-preregistered robustness check)
anova_model_log <- aov_ez(
  id = "Subject",
  dv = "log_last5_LT",
  data = data,
  within = "Interaction",
  between = "Congruency",
  type = 3
)

anova_model_log
anova_table_log <- anova(anova_model_log)
print(anova_table_log)

# Raw descriptives
table_desc_raw <- data %>%
  group_by(Interaction, Congruency) %>%
  summarise(
    M = mean(last5_LT, na.rm = TRUE),
    SD = sd(last5_LT, na.rm = TRUE),
    .groups = "drop"
  )

print(as.data.frame(table_desc_raw), digits = 5)

# Log descriptives (non-preregistered robustness check)
table_desc_log <- data %>%
  group_by(Interaction, Congruency) %>%
  summarise(
    M = mean(log_last5_LT, na.rm = TRUE),
    SD = sd(log_last5_LT, na.rm = TRUE),
    .groups = "drop"
  )

print(as.data.frame(table_desc_log), digits = 5)

# Planned comparisons: raw
t_hit_raw <- t.test(last5_LT ~ Congruency, data = filter(data, Interaction == "Hit"))
t_caress_raw <- t.test(last5_LT ~ Congruency, data = filter(data, Interaction == "Caress"))

# Holm correction across the two raw tests
raw_p <- c(Hit = t_hit_raw$p.value, Caress = t_caress_raw$p.value)
raw_p_holm <- p.adjust(raw_p, method = "holm")

# Planned comparisons: log 
t_hit_log <- t.test(log_last5_LT ~ Congruency, data = filter(data, Interaction == "Hit"))
t_caress_log <- t.test(log_last5_LT ~ Congruency, data = filter(data, Interaction == "Caress"))

# Holm correction across the two log tests
log_p <- c(Hit = t_hit_log$p.value, Caress = t_caress_log$p.value)
log_p_holm <- p.adjust(log_p, method = "holm")

table <- tibble(
  Interaction = c("Hit", "Hit", "Caress", "Caress"),
  Metric = c("Raw", "Log", "Raw", "Log"),
  t = c(
    unname(t_hit_raw$statistic),
    unname(t_hit_log$statistic),
    unname(t_caress_raw$statistic),
    unname(t_caress_log$statistic)
  ),
  df = c(
    unname(t_hit_raw$parameter),
    unname(t_hit_log$parameter),
    unname(t_caress_raw$parameter),
    unname(t_caress_log$parameter)
  ),
  p_raw = c(
    t_hit_raw$p.value,
    t_hit_log$p.value,
    t_caress_raw$p.value,
    t_caress_log$p.value
  ),
  p_holm = c(
    raw_p_holm["Hit"],
    log_p_holm["Hit"],
    raw_p_holm["Caress"],
    log_p_holm["Caress"]
  )
)

print(as.data.frame(table), digits = 5)

# ==========
# 6.1 Exploratory comparison: Hit vs Caress (collapsed across Congruency)
# ==========
t_interaction <- t.test(last5_LT ~ Interaction, data = data)
t_interaction


# -----------------------------
# 7. Plot: condition means ± SE
# -----------------------------
# Summary table for plotting
plot_summary <- data %>%
  group_by(Congruency, Interaction) %>%
  summarise(
    n = n(),
    mean = mean(last5_LT, na.rm = TRUE),
    sd = sd(last5_LT, na.rm = TRUE),
    se = sd / sqrt(n),
    .groups = "drop"
  ) %>%
  mutate(
    Interaction = factor(Interaction, levels = c("Caress", "Hit")),
    Congruency = factor(Congruency, levels = c("Congruent", "Incongruent")),
    cond = interaction(Interaction, Congruency, sep = "_"),
    x_pos = case_when(
      Interaction == "Caress" & Congruency == "Congruent"   ~ 1.00,
      Interaction == "Caress" & Congruency == "Incongruent" ~ 1.07,
      Interaction == "Hit"    & Congruency == "Congruent"   ~ 1.15,
      Interaction == "Hit"    & Congruency == "Incongruent" ~ 1.22
    )
  )

# Colors
plot_cols <- c(
  "Caress_Congruent"   = "#8bc0b7",
  "Caress_Incongruent" = "#C7E3DD",
  "Hit_Congruent"      = "#ebc146",
  "Hit_Incongruent"    = "#F5D98A"
)

# Significance labels from Holm-corrected raw p values
sig_labels <- tibble(
  Interaction = c("Caress", "Hit"),
  x_left = c(1.00, 1.15),
  x_right = c(1.07, 1.22),
  x_mid = c(1.035, 1.185),
  p_holm = c(raw_p_holm["Caress"], raw_p_holm["Hit"]),
  sig = case_when(
    p_holm < .001 ~ "***",
    p_holm < .01  ~ "**",
    p_holm < .05  ~ "*",
    TRUE          ~ "ns"
  )
)

# Set y positions for significance bars
y_max <- max(plot_summary$mean + plot_summary$se, na.rm = TRUE)
sig_labels <- sig_labels %>%
  mutate(
    y = y_max + 1.2,
    y_text = y + 0.4
  )

# Plot
p <- ggplot(
  plot_summary,
  aes(x = x_pos, y = mean, fill = cond)
) +
  geom_hline(
    yintercept = seq(25, 45, by = 5),
    color = "grey85",
    linewidth = 0.205
  ) +
  geom_col(width = 0.06) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    width = 0.02,
    linewidth = 0.32,
    color = "grey0"
  ) +
  scale_fill_manual(values = plot_cols) +
  coord_cartesian(ylim = c(25, y_max + 2.5)) +
  scale_x_continuous(
    breaks = c(1.00, 1.07, 1.15, 1.22),
    labels = c("Con", "Incon", "Con", "Incon")
  ) +
  labs(
    x = NULL,
    y = "Mean LT to final 5 videos (s)"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "none",
    # Axis lines
    axis.line.x = element_line(color = "grey30", linewidth = 0.31),
    axis.line.y = element_line(color = "grey30", linewidth = 0.31),
    
    # Axis tick marks
    axis.ticks.y = element_line(color = "grey30", linewidth = 0.31),
    axis.ticks.x = element_blank(),
    
    # Axis tick labels
    axis.text.x = element_text(color = "grey30"),
    axis.text.y = element_text(color = "grey30"),
    
    # Axis titles
    axis.title.x = element_text(color = "grey30"),
    axis.title.y = element_text(color = "grey30")
  ) +
  # # significance brackets
  geom_segment(
    data = sig_labels,
    aes(x = x_left, xend = x_right, y = y, yend = y),
    inherit.aes = FALSE,
    linewidth = 0.3
  ) +
  geom_segment(
    data = sig_labels,
    aes(x = x_left, xend = x_left, y = y - 0.25, yend = y),
    inherit.aes = FALSE,
    linewidth = 0.3
  ) +
  geom_segment(
    data = sig_labels,
    aes(x = x_right, xend = x_right, y = y - 0.25, yend = y),
    inherit.aes = FALSE,
    linewidth = 0.3
  )+
  geom_text(
    data = sig_labels,
    aes(x = x_mid, y = y_text, label = sig),
    inherit.aes = FALSE,
    size = 5
  ) +
  # # group labels under the bars
  annotate("text", x = 1.035, y = min(plot_summary$mean) - 3, label = "Caress", size = 4) +
  annotate("text", x = 1.185, y = min(plot_summary$mean) - 3, label = "Hit", size = 4)

print(p)


# -----------------------------
# 8. Exploratory analyses
# -----------------------------

options(contrasts = c("contr.sum", "contr.poly"))

data_explor <- data %>%
  mutate(
    first_video_LT = `1st Video`,
    Age_c = scale(AgeDays, center = TRUE, scale = TRUE)[, 1],
    Gender = factor(Gender, levels = c("female", "male"))
  )

# ==========
trial_data <- data %>%
  select(Subject, Congruency, Interaction,
         `1st Video`, `2nd Video`, `3rd Video`,
         `4th Video`, `5th Video`, `6th Video`) %>%
  pivot_longer(
    cols      = `1st Video`:`6th Video`,
    names_to  = "Trial",
    values_to = "LT"
  ) %>%
  mutate(
    Trial = case_when(
      Trial == "1st Video" ~ 1,
      Trial == "2nd Video" ~ 2,
      Trial == "3rd Video" ~ 3,
      Trial == "4th Video" ~ 4,
      Trial == "5th Video" ~ 5,
      Trial == "6th Video" ~ 6
    ),
    Congruency  = factor(Congruency,  levels = c("Congruent", "Incongruent")),
    Interaction = factor(Interaction, levels = c("Caress", "Hit")),
    cond        = interaction(Interaction, Congruency, sep = "_")
  )

# Colors matching Study 2 palette
cols_line <- c(
  "Caress_Congruent"   = "#7AB4A8",
  "Caress_Incongruent" = "#B8D9D4",
  "Hit_Congruent"      = "#E5B637",
  "Hit_Incongruent"    = "#F2D588"
)

# Summary
trial_summary <- trial_data %>%
  group_by(cond, Interaction, Congruency, Trial) %>%
  summarise(
    mean = mean(LT, na.rm = TRUE),
    se   = sd(LT, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  )

ggplot(trial_summary,
       aes(x = Trial, y = mean,
           color = cond, linetype = Congruency, group = cond)) +
  # shade trials 2-6 to indicate post-exposure region
  annotate("rect",
           xmin = 1.5, xmax = 6.5,
           ymin = -Inf, ymax = Inf,
           fill = "grey95", alpha = 0.6
  ) +
  annotate("text",
           x = 1, y = 9.5,
           label = "Pre", size = 3.5, color = "grey50"
  ) +
  annotate("text",
           x = 4, y = 9.5,
           label = "Post-exposure", size = 3.5, color = "grey50"
  ) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2.5, shape = 21,
             aes(fill = cond), color = "white", stroke = 0.3) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    width = 0.15,
    linewidth = 0.3
  ) +
  scale_color_manual(values = cols_line) +
  scale_fill_manual(values  = cols_line) +
  scale_linetype_manual(values = c("Congruent" = "solid", "Incongruent" = "dashed")) +
  facet_wrap(~ Interaction, ncol = 2) +
  scale_x_continuous(breaks = 1:6) +
  labs(
    x        = "Video presentation",
    y        = "Mean LT (s)",
    linetype = "Congruency",
    color    = NULL,
    fill     = NULL
  ) +
  theme_classic(base_size = 14) +
  theme(
    text            = element_text(color = "grey30"),
    axis.line       = element_line(color = "grey30", linewidth = 0.3),
    axis.ticks      = element_line(color = "grey30", linewidth = 0.3),
    legend.position = "bottom",
    strip.text      = element_text(color = "grey30", size = 13),
    strip.background = element_blank()
  )
# ==========

# ==========
# 8.1 Baseline equivalence check
# Are congruent and incongruent conditions comparable
# at trial 1, before auditory exposure?
# ==========

baseline_data <- data_explor %>%
  mutate(trial1_LT = first_video_LT)

# Separate t-tests within each action type
t_baseline_caress <- t.test(
  trial1_LT ~ Congruency,
  data = filter(baseline_data, Interaction == "Caress")
)
print(t_baseline_caress)

t_baseline_hit <- t.test(
  trial1_LT ~ Congruency,
  data = filter(baseline_data, Interaction == "Hit")
)
print(t_baseline_hit)

# Holm correction across the two baseline tests
p_baseline_holm <- p.adjust(
  c(Caress = t_baseline_caress$p.value,
    Hit    = t_baseline_hit$p.value),
  method = "holm"
)
print(p_baseline_holm)

# ==========
# 8.2 First-video LT: Hit vs. Caress, age, gender
# Does baseline LT differ by action type or demographics?
# ==========

# Descriptives
first_video_desc <- data_explor %>%
  group_by(Interaction) %>%
  summarise(
    N  = n(),
    M  = mean(first_video_LT, na.rm = TRUE),
    SD = sd(first_video_LT, na.rm = TRUE),
    .groups = "drop"
  )
print(as.data.frame(first_video_desc), digits = 5)

# Condition means for the text (e.g., "8.90 vs. 8.17 s")
first_video_by_cond <- data_explor %>%
  group_by(Interaction, Congruency) %>%
  summarise(M = mean(first_video_LT, na.rm = TRUE), .groups = "drop")
print(first_video_by_cond)

# Main-effects model (action type, age, gender)
fit_first_video <- lmer(
  first_video_LT ~ Interaction + Age_c + Gender + (1 | Subject),
  data = data_explor
)
car::Anova(fit_first_video, type = 3)

# ==========
# 8.3 Is the congruency effect independent of baseline attention?
# ==========
fit_baseline <- lmer(
  last5_LT ~ Interaction * (Congruency + first_video_LT) + (1 | Subject),
  data = data_explor
)
car::Anova(fit_baseline, type = 3)

# ==========
# 8.4 Age and gender effects on last-five-trials LT
# ==========
fit_demo <- lmer(
  last5_LT ~ Interaction * Congruency + Gender + Age_c + (1 | Subject),
  data = data_explor
)
car::Anova(fit_demo, type = 3)