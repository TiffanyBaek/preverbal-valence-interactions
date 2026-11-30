# -----------------------------
# 1. Load packages
# -----------------------------
library(tidyverse)
library(broom)
library(car)


# -----------------------------
# 2. Read data
# -----------------------------
df <- read.csv("Study1_Data.csv")


# -----------------------------
# 3. Prepare Data for analysis
# -----------------------------
# Aggregate LT across first and second halves of each trial type
# and compute raw proportions and empirical logit scores
analysis_df <- df %>%
  group_by(ID, ActionType, Order, Gender, AgeDays) %>%
  summarise(
    Social_LT = Social_LT_FirstHalf + Social_LT_SecondHalf,
    NonSocial_LT = NonSocial_LT_FirstHalf + NonSocial_LT_SecondHalf,
    .groups = "drop"
  ) %>%
  mutate(
    Total_LT = Social_LT + NonSocial_LT,
    Prop_Social = Social_LT / Total_LT,
    Prop_NonSocial = NonSocial_LT / Total_LT,
    Elogit = log((Social_LT + 0.5) / (NonSocial_LT + 0.5))
  ) %>%
  filter(!is.na(Elogit))


# -----------------------------
# 4. Preregistered analyses
# -----------------------------
# Code trial order into a mean-centered covariate:
# -0.5 = antisocial-first, +0.5 = prosocial-first
analysis_df <- analysis_df %>%
  mutate(
    OrderCovariate = ifelse(Order == "Prosocial_first", 0.5, -0.5)
  )

# Test whether social looking preference differs from chance
# (Elogit = 0) within prosocial and antisocial trials, controlling for trial order.

pro <- analysis_df %>% filter(ActionType == "prosocial")
anti <- analysis_df %>% filter(ActionType == "antisocial")

m_pro <- lm(Elogit ~ OrderCovariate, data = pro)
m_anti <- lm(Elogit ~ OrderCovariate, data = anti)

# Model summaries
summary(m_pro)
summary(m_anti)

# 95% confidence intervals
ci_prosocial <- confint(m_pro)
ci_antisocial <- confint(m_anti)

# Holm correction for the two planned intercept tests
p_table <- bind_rows(
  tidy(m_pro) %>% filter(term == "(Intercept)") %>% mutate(ActionType = "Prosocial"),
  tidy(m_anti) %>% filter(term == "(Intercept)") %>%  mutate(ActionType = "Antisocial")
) %>%
  select(ActionType, estimate, std.error, statistic, p.value) %>%
  mutate(p_holm = p.adjust(p.value, method = "holm"))
print(p_table)


# -----------------------------
# 5. Descriptive statistics
# -----------------------------
# Raw social looking proportions
desc_table <- tibble(
  ActionType = c("Prosocial", "Antisocial"),
  Mean = c(mean(pro$Prop_Social), mean(anti$Prop_Social)),
  SD = c(sd(pro$Prop_Social), sd(anti$Prop_Social))
)
cat(
  "Prosocial: Mean =", round(desc_table$Mean[1] * 100, 1), "%, SD =", round(desc_table$SD[1], 3), "\n",
  "Antisocial: Mean =", round(desc_table$Mean[2] * 100, 1), "%, SD =", round(desc_table$SD[2], 3), "\n"
)


# -----------------------------
# 6. Figure
# -----------------------------
# Plot empirical logit scores
plot_df <- analysis_df %>%
  mutate(
    ActionType = factor(
      ActionType,
      levels = c("prosocial", "antisocial"),
      labels = c("Caress", "Hit")
    )
  )

cols <- c(Caress = "#7AB4A8", Hit = "#E5B637")

sig_df <- tibble(
  ActionType = factor(c("Caress", "Hit"), levels = c("Caress", "Hit")),
  sig = ifelse(p_table$p_holm < .05, "*", "ns")
) %>%
  left_join(
    plot_df %>%
      group_by(ActionType) %>%
      summarise(y_pos = max(Elogit, na.rm = TRUE) + 0.20, .groups = "drop"),
    by = "ActionType"
  )

ggplot(plot_df, aes(x = ActionType, y = Elogit, fill = ActionType)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.3) +
  geom_violin(color = NA, alpha = 0.35, width = 0.9, trim = FALSE) +
  geom_jitter(
    shape = 21,
    color = "white",
    stroke = 0.3,
    width = 0.08,
    size = 1.8,
    alpha = 1
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 21,
    size = 2.8,
    fill = "black",
    color = "black"
  ) +
  stat_summary(
    fun.data = mean_cl_boot,
    geom = "errorbar",
    width = 0.16,
    linewidth = 0.3,
    color = "black"
  ) +
  geom_text(
    data = sig_df,
    aes(x = ActionType, y = y_pos, label = sig),
    inherit.aes = FALSE,
    size = 6,
    color = "black"
  ) +
  scale_fill_manual(values = cols) +
  labs(
    x = "Action type",
    y = "Social looking preference (empirical logit)"
  ) +
  theme_classic(base_size = 14) +
  theme(
    text = element_text(color = "grey30"),
    axis.line = element_line(color = "grey30", linewidth = 0.3),
    axis.ticks = element_line(color = "grey30", linewidth = 0.3),
    legend.position = "none"
  )


# -----------------------------
# 7. Exploratory analyses
# -----------------------------
# Age + gender
analysis_df <- analysis_df %>%
  mutate(
    Age_c = scale(AgeDays, center = TRUE, scale = FALSE)[,1],
    Gender = factor(Gender)
  )

pro  <- analysis_df %>% filter(ActionType == "prosocial")
anti <- analysis_df %>% filter(ActionType == "antisocial")

m_pro_age_gender  <- lm(Elogit ~ Gender + Age_c, data = pro)
m_anti_age_gender <- lm(Elogit ~ Gender + Age_c, data = anti)

summary(m_pro_age_gender)
summary(m_anti_age_gender)