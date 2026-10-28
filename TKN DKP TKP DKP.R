
# TKN DKN TKP DKP Nutrient Panel Final Plots By Analyte (JUST outliers Removed) ---------

library(tidyverse)
library(ggplot2)

nutrientpanel_data <- all_sites%>% 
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
all_plot_kheldhal <- nutrientpanel_data %>%
  filter(
    component %in% c(
      "TKN",
      "DKN",
      "TKP",
      "DKP"
    )
  )


# Calculate the ±20% acceptance range
# separately for EACH site and EACH analyte
baseline_20 <- all_plot_kheldhal %>%
  filter(holding_time == 0) %>%
  group_by(site, component) %>%
  summarise(
    initial_mean = mean(final_concentration, na.rm = TRUE),
    lower_20 = initial_mean * 0.80, #20% upper and lower bound of the initial mean T=0
    upper_20 = initial_mean * 1.20,
    .groups = "drop"
  )

# Add the ±20% range to every observation
all_plot_kheldhal <- all_plot_kheldhal %>%
  left_join( #join the baseline_20 newly calculated data back into the all_plot_kheldhal main data frame
    baseline_20,
    by = c("site", "component")
  )

# Log the holding time (spread out the timings on the x-axis)
all_plot_kheldhal <- all_plot_kheldhal %>%
  mutate(
    holding_time_log = log1p(holding_time)
  )



# TKP ----------------------------------------------------------

ggplot(
  all_plot_kheldhal %>%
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
  all_plot_kheldhal %>%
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
  all_plot_kheldhal %>%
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
  all_plot_kheldhal %>%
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







# TKN, DKN, TKP, DKP: Combined 4-panel figure ----------------

library(tidyverse)
library(ggplot2)

# Order the analytes in the final figure
all_plot_kheldhal <- all_plot_kheldhal %>%
  mutate(
    component = factor(
      component,
      levels = c("TKN", "DKN", "TKP", "DKP")
    )
  )

# Combined plot
kheldhal_combined_plot <- ggplot(
  all_plot_kheldhal,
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
  
  # Laboratory measurement uncertainty
  geom_errorbar(
    aes(
      ymin = final_concentration -
        final_concentration * uncertainty / 100,
      ymax = final_concentration +
        final_concentration * uncertainty / 100
    ),
    width = 0.08
  ) +
  
  # Individual triplicate measurements
  geom_point(
    aes(shape = factor(triplicate)),
    size = 2.2,
    fill = NA
  ) +
  
  scale_shape_manual(
    values = c(
      "1" = 21,
      "2" = 22,
      "3" = 24
    )
  ) +
  
  # Four analytes in one figure; sites within each panel
  facet_grid(
    component ~ site,
    scales = "free_y"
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
    y = "Concentration (mg/L)",
    shape = "Triplicate",
    title = "Kjeldahl Nitrogen and Phosphorus Concentrations Across Holding Time",
    subtitle = paste(
      "Triplicate measurements with laboratory measurement uncertainty",
      "and ±20% change from initial concentration"
    )
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid = element_blank(),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Display the figure
kheldhal_combined_plot

# Save a high-resolution version
ggsave(
  "~/Desktop/Kjeldahl_Combined_4_Panel_Plot.png",
  plot = kheldhal_combined_plot,
  width = 16,
  height = 10,
  dpi = 300
)
