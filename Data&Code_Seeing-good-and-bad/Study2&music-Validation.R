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
  "Study2&music-Validation.csv",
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
# 4. Reshape to long format
# -----------------------------
# P = Positive music excerpts
# N = Negative music excerpts
# Car = Caress (positive) interaction videos
# Hit = Hit (negative) interaction videos

ratings_long <- data %>%
  pivot_longer(
    cols = c(P1:P6, N1:N6, Car1:Car6, Hit1:Hit6),
    names_to = "stimulus",
    values_to = "rating"
  ) %>%
  mutate(
    rating = as.numeric(rating),
    modality = case_when(
      str_detect(stimulus, "^(P|N)") ~ "music",
      str_detect(stimulus, "^(Car|Hit)") ~ "video",
      TRUE ~ NA_character_
    ),
    valence = case_when(
      str_detect(stimulus, "^P") ~ "positive",
      str_detect(stimulus, "^Car") ~ "positive",
      str_detect(stimulus, "^N") ~ "negative",
      str_detect(stimulus, "^Hit") ~ "negative",
      TRUE ~ NA_character_
    )
  )

# -----------------------------
# 5. One-sample t-tests per stimulus
#    Against 0, with Holm correction across all 24 stimuli
# -----------------------------
stim_tests <- ratings_long %>%
  group_by(modality, valence, stimulus) %>%
  summarise(
    n = sum(!is.na(rating)),
    mean = mean(rating, na.rm = TRUE),
    sd = sd(rating, na.rm = TRUE),
    se = sd / sqrt(n),
    test = list(t.test(rating, mu = 0)),
    .groups = "drop"
  ) %>%
  mutate(
    t_value = sapply(test, function(x) unname(x$statistic)),
    df      = sapply(test, function(x) unname(x$parameter)),
    p_value = sapply(test, function(x) x$p.value)
  ) %>%
  select(-test) %>%
  mutate(
    p_holm = p.adjust(p_value, method = "holm")
  )

print(stim_tests)
max(stim_tests$p_holm, na.rm = TRUE)

# -----------------------------
# 6. Tables S2 = music, S3 = video
# -----------------------------
table_S2_music <- stim_tests %>%
  filter(modality == "music") %>%
  select(
    stimulus, valence, n, mean, sd, se, t_value, df, p_value, p_holm
  ) %>%
  arrange(valence, stimulus)

table_S3_video <- stim_tests %>%
  filter(modality == "video") %>%
  select(
    stimulus, valence, n, mean, sd, se, t_value, df, p_value, p_holm
  ) %>%
  arrange(valence, stimulus)

print(table_S2_music)
print(table_S3_video)

# -----------------------------
# 7. Figures: error bars = ±1 SE
# -----------------------------
plot_df <- stim_tests %>%
  mutate(
    stimulus_num = as.numeric(str_extract(stimulus, "\\d+"))
  )

plot_df <- plot_df %>%
  mutate(
    sig = case_when(
      p_holm < .001 ~ "***",
      p_holm < .01  ~ "**",
      p_holm < .05  ~ "*",
      TRUE ~ ""
    )
  )

pos_dark  <- "#8bc0b7"
pos_light <- "#C7E3DD"

neg_dark  <- "#ebc146"
neg_light <- "#F5D98A"

#Figure: music
music_plot_df <- plot_df %>%
  filter(modality == "music") %>%
  mutate(
    stimulus = factor(
      stimulus,
      levels = rev(c("P1","P2","P3","P4","P5","P6",
                     "N1","N2","N3","N4","N5","N6"))
    )
  ) %>%
  arrange(stimulus) %>%
  mutate(
    fill_col = c(
      colorRampPalette(c(pos_dark, pos_light))(6),
      colorRampPalette(c(neg_light, neg_dark))(6)
    )
  )

fig_music <- ggplot(
  music_plot_df,
  aes(x = stimulus, y = mean, fill = fill_col)
) +
  geom_hline(
    yintercept = seq(-5, 5, by = 1),
    color = "grey85",
    linewidth = 0.3
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey35",
    linewidth = 0.4
  ) +
  geom_col(width = 0.72) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    width = 0.2,
    linewidth = 0.3
  ) +
  geom_text(
    aes(
      label = sig,
      y = ifelse(mean > 0, mean + se + 0.4, mean - se - 0.4)
    ),
    size = 4
  ) +
  scale_fill_identity() +
  coord_flip(ylim = c(-5, 5)) +
  labs(
    x = NULL,
    y = "Mean valence rating (±1 SE)",
    title = "Figure 3A. Valence ratings for musical excerpts"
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

print(fig_music)

#Figure 3B: video
video_plot_df <- plot_df %>%
  filter(modality == "video") %>%
  mutate(
    stimulus = factor(
      stimulus,
      levels = rev(c("Car1","Car2","Car3","Car4","Car5","Car6",
                     "Hit1","Hit2","Hit3","Hit4","Hit5","Hit6"))
    )
  ) %>%
  arrange(stimulus) %>%
  mutate(
    fill_col = c(
      colorRampPalette(c(pos_dark, pos_light))(6),
      colorRampPalette(c(neg_light, neg_dark))(6)
    )
  )

fig_video <- ggplot(
  video_plot_df,
  aes(x = stimulus, y = mean, fill = fill_col)
) +
  geom_hline(
    yintercept = seq(-5, 5, by = 1),
    color = "grey85",
    linewidth = 0.3
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey35",
    linewidth = 0.4
  ) +
  geom_col(width = 0.72) +
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    width = 0.2,
    linewidth = 0.3
  ) +
  geom_text(
    aes(
      label = sig,
      y = ifelse(mean > 0, mean + se + 0.4, mean - se - 0.4)
    ),
    size = 4
  )+
  scale_fill_identity() +
  coord_flip(ylim = c(-5, 5)) +
  labs(
    x = NULL,
    y = "Mean valence rating (±1 SE)",
    title = "Figure 3B. Valence ratings for interaction videos"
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

print(fig_video)