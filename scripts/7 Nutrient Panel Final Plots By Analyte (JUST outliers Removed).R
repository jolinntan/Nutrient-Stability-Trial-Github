# ============================================================
# 07_NUTRIENT PANEL FINAL PLOTS
# Nutrient Stability Trial
#
# Purpose:
# Generate nutrient concentration stability plots across
# holding times for individual analytes, showing triplicate
# measurements, laboratory measurement uncertainty, and
# ±20% acceptance ranges relative to initial concentrations.
#
# Includes:
# - NOX-N, NH4-N and PO4-P plots using QA/QC-passed data
#   with triplicate outliers removed.
# - TKP,TKN, DKP,DKN plots using the original dataset (all_sites), without
#   the triplicate outlier removal process.


# 7 Nutrient Panel Final Plots By Analyte (JUST outliers Removed) ---------

library(tidyverse)
library(ggplot2)

nutrientpanel_data <- all_sites_triplicate_qaqc_pass %>% 
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    uncertainty,
    pql
  )


# # Start plotting --------------------------------------------------------

# Select the 5 analytes of interest
all_plot <- nutrientpanel_data %>%
  filter(
    component %in% c(
      "NOX-N",
      "PO4-P",
      "NH4-N",
      "TKP",
      "DKP",
      "TKN",
      "DKN"
    )
  )


# Calculate the ±20% acceptance range
# separately for EACH site and EACH analyte
baseline_20 <- all_plot %>%
  filter(holding_time == 0) %>%
  group_by(site, component) %>%
  summarise(
    initial_mean = mean(final_concentration, na.rm = TRUE),
    lower_20 = initial_mean * 0.80, #20% upper and lower bound of the initial mean T=0
    upper_20 = initial_mean * 1.20,
    .groups = "drop"
  )

# Add the ±20% range to every observation
all_plot <- all_plot %>%
  left_join( #join the baseline_20 newly calculated data back into the all_plot main data frame
    baseline_20,
    by = c("site", "component")
  )

# Log the holding time (spread out the timings on the x-axis)
all_plot <- all_plot %>%
  mutate(
    holding_time_log = log1p(holding_time)
  )


# NOX-N ----------------------------------------------------------

ggplot(
  all_plot %>%
    filter(component == "NOX-N"),
  aes(
    x = holding_time_log,
    y = final_concentration
  )
) +
  geom_ribbon(
    aes(ymin = -Inf, ymax = lower_20),
    fill = "red",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = lower_20, ymax = upper_20),
    fill = "green",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = upper_20, ymax = Inf),
    fill = "red",
    alpha = 0.15
  ) +
  geom_line(
    aes(y = lower_20),
    linetype = "dashed"
  ) +
  geom_line(
    aes(y = upper_20),
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  geom_point(
    aes(shape = factor(triplicate)),
    size = 2.5,
    fill = NA
  ) +
  scale_shape_manual(
    values = c(
      "1" = 21,
      "2" = 22,
      "3" = 24
    )
  ) +
  facet_wrap(
    ~ site,
    scales = "free",
    ncol = 3
  ) +
  scale_x_continuous(
    breaks = log1p(c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )),
    labels = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(accuracy = 0.001)
  ) +
  labs(
    x = "Holding Time (h)",
    y = "NOx-N Concentration (mg/L)",
    shape = "Triplicate",
    title = "NOx-N Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )


# NH4-N ----------------------------------------------------------

ggplot(
  all_plot %>%
    filter(component == "NH4-N"),
  aes(
    x = holding_time_log,
    y = final_concentration
  )
) +
  geom_ribbon(
    aes(ymin = -Inf, ymax = lower_20),
    fill = "red",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = lower_20, ymax = upper_20),
    fill = "green",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = upper_20, ymax = Inf),
    fill = "red",
    alpha = 0.15
  ) +
  geom_line(
    aes(y = lower_20),
    linetype = "dashed"
  ) +
  geom_line(
    aes(y = upper_20),
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  geom_point(
    aes(shape = factor(triplicate)),
    size = 2.5,
    fill = NA
  ) +
  scale_shape_manual(
    values = c(
      "1" = 21,
      "2" = 22,
      "3" = 24
    )
  ) +
  facet_wrap(
    ~ site,
    scales = "free",
    ncol = 3
  ) +
  scale_x_continuous(
    breaks = log1p(c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )),
    labels = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(accuracy = 0.001)
  ) +
  labs(
    x = "Holding Time (h)",
    y = expression(NH[4]*"-N Concentration (mg/L)"),
    shape = "Triplicate",
    title = expression(NH[4]*"-N Concentrations Across Holding Time"),
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )



# PO4-P ----------------------------------------------------------

ggplot(
  all_plot %>%
    filter(component == "PO4-P"),
  aes(
    x = holding_time_log,
    y = final_concentration
  )
) +
  geom_ribbon(
    aes(ymin = -Inf, ymax = lower_20),
    fill = "red",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = lower_20, ymax = upper_20),
    fill = "green",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = upper_20, ymax = Inf),
    fill = "red",
    alpha = 0.15
  ) +
  geom_line(
    aes(y = lower_20),
    linetype = "dashed"
  ) +
  geom_line(
    aes(y = upper_20),
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  geom_point(
    aes(shape = factor(triplicate)),
    size = 2.5,
    fill = NA
  ) +
  scale_shape_manual(
    values = c(
      "1" = 21,
      "2" = 22,
      "3" = 24
    )
  ) +
  facet_wrap(
    ~ site,
    scales = "free",
    ncol = 3
  ) +
  scale_x_continuous(
    breaks = log1p(c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )),
    labels = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(accuracy = 0.001)
  ) +
  
  labs(
    x = "Holding Time (h)",
    y = expression("PO"[4]*"-P Concentration (mg/L)"),
    shape = "Triplicate",
    title = expression("PO"[4]*"-P Concentrations Across Holding Time"),
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )







# separate thing for kheldhals bc no triplicate removal process -----------


library(tidyverse)
library(ggplot2)

nutrientpanel_data <- all_sites %>% 
  select(
    site,
    holding_time,
    triplicate,
    component,
    final_concentration,
    uncertainty,
    pql
  )


# # Start plotting --------------------------------------------------------

# Select the 5 analytes of interest
all_plot <- nutrientpanel_data %>%
  filter(
    component %in% c(
      "NOX-N",
      "PO4-P",
      "NH4-N",
      "TKP",
      "DKP",
      "TKN",
      "DKN"
    )
  )


# Calculate the ±20% acceptance range
# separately for EACH site and EACH analyte
baseline_20 <- all_plot %>%
  filter(holding_time == 0) %>%
  group_by(site, component) %>%
  summarise(
    initial_mean = mean(final_concentration, na.rm = TRUE),
    lower_20 = initial_mean * 0.80, #20% upper and lower bound of the initial mean T=0
    upper_20 = initial_mean * 1.20,
    .groups = "drop"
  )

# Add the ±20% range to every observation
all_plot <- all_plot %>%
  left_join( #join the baseline_20 newly calculated data back into the all_plot main data frame
    baseline_20,
    by = c("site", "component")
  )

# Log the holding time (spread out the timings on the x-axis)
all_plot <- all_plot %>%
  mutate(
    holding_time_log = log1p(holding_time)
  )














# TKP ----------------------------------------------------------

ggplot(
  all_plot %>%
    filter(component == "TKP"),
  aes(
    x = holding_time_log,
    y = final_concentration
  )
) +
  geom_ribbon(
    aes(ymin = -Inf, ymax = lower_20),
    fill = "red",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = lower_20, ymax = upper_20),
    fill = "green",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = upper_20, ymax = Inf),
    fill = "red",
    alpha = 0.15
  ) +
  geom_line(
    aes(y = lower_20),
    linetype = "dashed"
  ) +
  geom_line(
    aes(y = upper_20),
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  geom_point(
    aes(shape = factor(triplicate)),
    size = 2.5,
    fill = NA
  ) +
  scale_shape_manual(
    values = c(
      "1" = 21,
      "2" = 22,
      "3" = 24
    )
  ) +
  facet_wrap(
    ~ site,
    scales = "free",
    ncol = 3
  ) +
  scale_x_continuous(
    breaks = log1p(c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )),
    labels = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(accuracy = 0.01)
  ) +
  labs(
    x = "Holding Time (h)",
    y = "TKP Concentration (mg/L)",
    shape = "Triplicate",
    title = "TKP Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )








# DKP ----------------------------------------------------------

ggplot(
  all_plot %>%
    filter(component == "DKP"),
  aes(
    x = holding_time_log,
    y = final_concentration
  )
) +
  geom_ribbon(
    aes(ymin = -Inf, ymax = lower_20),
    fill = "red",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = lower_20, ymax = upper_20),
    fill = "green",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = upper_20, ymax = Inf),
    fill = "red",
    alpha = 0.15
  ) +
  geom_line(
    aes(y = lower_20),
    linetype = "dashed"
  ) +
  geom_line(
    aes(y = upper_20),
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  geom_point(
    aes(shape = factor(triplicate)),
    size = 2.5,
    fill = NA
  ) +
  scale_shape_manual(
    values = c(
      "1" = 21,
      "2" = 22,
      "3" = 24
    )
  ) +
  facet_wrap(
    ~ site,
    scales = "free",
    ncol = 3
  ) +
  scale_x_continuous(
    breaks = log1p(c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )),
    labels = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(accuracy = 0.01)
  ) +
  labs(
    x = "Holding Time (h)",
    y = "DKP Concentration (mg/L)",
    shape = "Triplicate",
    title = "DKP Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )



# DKN ----------------------------------------------------------

ggplot(
  all_plot %>%
    filter(component == "DKN"),
  aes(
    x = holding_time_log,
    y = final_concentration
  )
) +
  geom_ribbon(
    aes(ymin = -Inf, ymax = lower_20),
    fill = "red",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = lower_20, ymax = upper_20),
    fill = "green",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = upper_20, ymax = Inf),
    fill = "red",
    alpha = 0.15
  ) +
  geom_line(
    aes(y = lower_20),
    linetype = "dashed"
  ) +
  geom_line(
    aes(y = upper_20),
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  geom_point(
    aes(shape = factor(triplicate)),
    size = 2.5,
    fill = NA
  ) +
  scale_shape_manual(
    values = c(
      "1" = 21,
      "2" = 22,
      "3" = 24
    )
  ) +
  facet_wrap(
    ~ site,
    scales = "free",
    ncol = 3
  ) +
  scale_x_continuous(
    breaks = log1p(c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )),
    labels = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(accuracy = 0.01)
  ) +
  labs(
    x = "Holding Time (h)",
    y = "DKP Concentration (mg/L)",
    shape = "Triplicate",
    title = "DKN Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )




# TKN ----------------------------------------------------------

ggplot(
  all_plot %>%
    filter(component == "TKN"),
  aes(
    x = holding_time_log,
    y = final_concentration
  )
) +
  geom_ribbon(
    aes(ymin = -Inf, ymax = lower_20),
    fill = "red",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = lower_20, ymax = upper_20),
    fill = "green",
    alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = upper_20, ymax = Inf),
    fill = "red",
    alpha = 0.15
  ) +
  geom_line(
    aes(y = lower_20),
    linetype = "dashed"
  ) +
  geom_line(
    aes(y = upper_20),
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  geom_point(
    aes(shape = factor(triplicate)),
    size = 2.5,
    fill = NA
  ) +
  scale_shape_manual(
    values = c(
      "1" = 21,
      "2" = 22,
      "3" = 24
    )
  ) +
  facet_wrap(
    ~ site,
    scales = "free",
    ncol = 3
  ) +
  scale_x_continuous(
    breaks = log1p(c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )),
    labels = c(
      0, 1, 2, 3, 6, 9, 12,
      24, 48, 96, 168, 336, 672
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(accuracy = 0.01)
  ) +
  labs(
    x = "Holding Time (h)",
    y = "TKN Concentration (mg/L)",
    shape = "Triplicate",
    title = "TKN Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  )

