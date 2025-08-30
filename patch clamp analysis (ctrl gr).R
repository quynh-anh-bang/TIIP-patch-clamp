library(ggpubr)
library(rstatix)

library(tidyverse)
library(ggplot2)
df <- read_csv("D:/Integrated Sciences/intern/data/anh/patch clamp_control group.csv")
df <- rename(df,
             current= "current (pA)",
             capacitance = "capacitance (pF)",
             current_density = "current density (pA/pF)",
             internal_solution = "internal solution"
)

#sd should be sd of each voltage
df_summary <- df %>%
  group_by(voltage, internal_solution) %>%
  summarise(
    mean_current_density = mean(current_density, na.rm = TRUE),
    sd_current_density = sd(current_density, na.rm = TRUE),
    mean_current = mean(current, na.rm = TRUE),
    sd_current = sd(current, na.rm = TRUE)
  )

# Plot

fig <- ggplot(df_summary, aes(x = voltage, y = mean_current_density, color = internal_solution, group = internal_solution)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(
    ymin = mean_current_density - sd_current_density,
    ymax = mean_current_density + sd_current_density
  ), width = 0.2, position = position_dodge(0.05)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black")+
  labs(y = "Current Density (mean ± SD)")

# add statistical significance to graph
# Calculate p-values for each voltage
p_values <- df %>%
  group_by(voltage) %>%
  summarise(
    p = tryCatch(
      t.test(current_density ~ internal_solution)$p.value,
      error = function(e) NA_real_
    )
  )

# Get max mean_current_density at each voltage for label position
annotate_df <- df_summary %>%
  group_by(voltage) %>%
  summarise(y = max(mean_current_density)) %>%
  left_join(p_values, by = "voltage")
fig +
  geom_text(
    data = annotate_df,
    aes(x = voltage, y = y + 115, label = ifelse(p < 0.05, "*", "ns")),
    inherit.aes = FALSE,
    color = "black"
  )

fig1 <- ggplot(df_summary, aes(x = voltage, y = mean_current, color = internal_solution, group = internal_solution)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(
    ymin = mean_current - sd_current,
    ymax = mean_current + sd_current
  ), width = 0.2, position = position_dodge(0.05)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(y = "Current (mean ± SD)")