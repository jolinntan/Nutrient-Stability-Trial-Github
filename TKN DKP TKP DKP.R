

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


