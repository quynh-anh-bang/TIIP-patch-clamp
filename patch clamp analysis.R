library(ggpubr)
library(rstatix)
library(tidyverse)
library(ggplot2)

df <- read_csv("D:/Integrated Sciences/intern/data/anh/patch clamp.csv")
df <- rename(df,
             current= "current (pA)",
             capacitance = "capacitance (pF)",
             current_density = "current density (pA/pF)",
             internal_solution = "internal solution",
             bath_solution = "bath solution"
)

# Summarize by voltage, channel, bath_solution
df_summary <- df %>%
  group_by(voltage, channel, bath_solution) %>%
  summarise(
    mean_current_density = mean(current_density, na.rm = TRUE),
    sd_current_density = sd(current_density, na.rm = TRUE),
    mean_current = mean(current, na.rm = TRUE),
    sd_current = sd(current, na.rm = TRUE)
  ) %>%
  ungroup()

# ---- 1. Wild-type vs G144A comparison ----
# You may use a t-test or Wilcoxon test for each voltage
wt_vs_g144a <- df %>%
  filter(channel %in% c("wild type", "G144A")) %>%
  group_by(voltage) %>%
  t_test(current_density ~ channel) %>%
  adjust_pvalue(method = "BH") %>%
  add_significance()

print("Wild-type vs G144A (by voltage):")
print(wt_vs_g144a)

# ---- 2. Within G144A: NaCl vs choline chloride ----
g144a_nacl_choline <- df %>%
  filter(channel == "G144A", bath_solution %in% c("NaCl", "choline chloride")) %>%
  group_by(voltage) %>%
  t_test(current_density ~ bath_solution) %>%
  adjust_pvalue(method = "BH") %>%
  add_significance()

print("G144A: NaCl vs choline chloride (by voltage):")
print(g144a_nacl_choline)

# ---- 3. Within wild-type: with vs without Mg2+ ----
with_vs_without <- df %>%
  filter(channel == "wild type", internal_solution %in% c("with Mg2+", "without Mg2+")) %>%
  group_by(voltage) %>%
  t_test(current_density ~ internal_solution) %>%
  adjust_pvalue(method = "BH") %>%
  add_significance()


# ---- Plot ----
fig <- ggplot(df_summary, aes(x = voltage, y = mean_current_density, color = bath_solution, linetype = channel, group = interaction(channel, bath_solution))) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(
    ymin = mean_current_density - sd_current_density,
    ymax = mean_current_density + sd_current_density
  ), width = 0.2, position = position_dodge(0.05)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(y = "Current Density (mean ± SD)", color = "Bath Solution", linetype = "Channel") +
  theme_pubr()
print(fig)