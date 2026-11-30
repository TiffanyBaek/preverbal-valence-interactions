# -----------------------------
# 1. Load packages
# -----------------------------
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)

# -----------------------------
# 2. Read data
# -----------------------------
data <- read_csv(
  "Study3-Validation_Data.csv",
  show_col_types = FALSE
)

# -----------------------------
# 3. Descriptive statistics
# -----------------------------
# Sample size
N_total <- nrow(data)
cat("Total N =", N_total, "\n")

# Gender summary
gender_summary <- data %>%
  count(Gender, name = "n")
print(gender_summary)

# Age summary
age_summary <- data %>%
  summarise(
    n_age = sum(!is.na(Age)),
    mean_age = mean(Age, na.rm = TRUE),
    sd_age = sd(Age, na.rm = TRUE),
    min_age = min(Age, na.rm = TRUE),
    max_age = max(Age, na.rm = TRUE)
  )
print(age_summary)

# -----------------------------
# 4. Find Help / Hinder columns automatically
# -----------------------------
stim_cols <- names(data)[str_detect(names(data), regex("^(help|hinder)", ignore_case = TRUE))]
cat("Stimulus columns found:\n")
print(stim_cols)
if (length(stim_cols) == 0) stop("No columns starting with 'Help' or 'Hinder' found. Check names(data).")

# -----------------------------
# 5. Reshape to long format
# -----------------------------
ratings_long <- data %>%
  pivot_longer(
    cols = all_of(stim_cols),
    names_to = "stimulus",
    values_to = "rating"
  ) %>%
  mutate(
    rating = as.numeric(rating),
    condition = case_when(
      str_detect(stimulus, regex("^help",   ignore_case = TRUE)) ~ "help",
      str_detect(stimulus, regex("^hinder", ignore_case = TRUE)) ~ "hinder",
      TRUE ~ NA_character_
    ),
    stim_num = as.numeric(str_extract(stimulus, "\\d+"))
  )

# -----------------------------
# 6. One-sample t-tests per stimulus (vs 0, Holm across all stimuli)
# -----------------------------
stim_tests <- ratings_long %>%
  group_by(condition, stimulus, stim_num) %>%
  summarise(
    n    = sum(!is.na(rating)),
    mean = mean(rating, na.rm = TRUE),
    sd   = sd(rating, na.rm = TRUE),
    se   = sd / sqrt(n),
    test = list(t.test(rating, mu = 0)),
    .groups = "drop"
  ) %>%
  mutate(
    t_value = sapply(test, function(x) unname(x$statistic)),
    df      = sapply(test, function(x) unname(x$parameter)),
    p_value = sapply(test, function(x) x$p.value)
  ) %>%
  select(-test) %>%
  mutate(p_holm = p.adjust(p_value, method = "holm")) %>%
  arrange(condition, stim_num)

print(stim_tests)
max(stim_tests$p_holm, na.rm = TRUE)

# -----------------------------
# 7. Table
# -----------------------------
table_helphinder_video <- stim_tests %>%
  select(stimulus, condition, n, mean, sd, se, t_value, df, p_value, p_holm)
print(table_helphinder_video)

# -----------------------------
# 8. Figure: error bars = ±1 SE
# -----------------------------
pos_dark  <- "#8bc0b7"; pos_light <- "#C7E3DD"
neg_dark  <- "#ebc146"; neg_light <- "#F5D98A"

plot_df <- stim_tests %>%
  group_by(condition) %>%
  mutate(
    idx   = row_number(),
    n_cnd = n(),
    fill_col = if (first(condition) == "help")
      colorRampPalette(c(pos_dark, pos_light))(first(n_cnd))[idx]
    else
      colorRampPalette(c(neg_light, neg_dark))(first(n_cnd))[idx]
  ) %>%
  ungroup() %>%
  mutate(
    sig = case_when(
      p_holm < .001 ~ "***",
      p_holm < .01  ~ "**",
      p_holm < .05  ~ "*",
      TRUE ~ ""
    ),
    stimulus = factor(stimulus, levels = rev(stim_tests$stimulus))
  )

fig_helphinder_video <- ggplot(plot_df, aes(x = stimulus, y = mean, fill = fill_col)) +
  geom_hline(yintercept = seq(-5, 5, by = 1), color = "grey85", linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey35", linewidth = 0.4) +
  geom_col(width = 0.72) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.2, linewidth = 0.3) +
  geom_text(
    aes(label = sig, y = ifelse(mean > 0, mean + se + 0.4, mean - se - 0.4)),
    size = 4
  ) +
  scale_fill_identity() +
  coord_flip(ylim = c(-5, 5)) +
  labs(
    x = NULL,
    y = "Mean valence rating (±1 SE)",
    title = "Valence ratings for Help and Hinder interaction videos"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "none",
    axis.line = element_line(color = "grey30", linewidth = 0.3),
    axis.ticks.y = element_blank(),
    axis.ticks.x = element_line(color = "grey30", linewidth = 0.3),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(size = 11),
    plot.title = element_text(hjust = 0.5, size = 12)
  )

print(fig_helphinder_video)
