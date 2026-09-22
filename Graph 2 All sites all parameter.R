
#Does triplicate variability change with holding time at each site for each nutrient?

#cv calculations
cv_site_holding_nutrient <- cv_data %>%
  group_by(
    site,
    holding_time,
    component
  ) %>%
  summarise(
    
    n = sum(!is.na(final_concentration)),
    
    mean = mean(
      final_concentration,
      na.rm = TRUE
    ),
    
    sd = sd(
      final_concentration,
      na.rm = TRUE
    ),
    
    CV = (sd / mean) * 100,
    
    .groups = "drop"
  ) %>%
  arrange(
    site,
    component,
    holding_time
  )


#plot the graph

library(ggplot2)
library(dplyr)

ggplot(
  cv_site_holding_nutrient,
  aes(
    x = holding_time,
    y = CV,
    colour = site,
    group = site
  )
) +
  
  # CV values
  geom_point(
    size = 2.5
  ) +
  
  # Connect CV values across holding time
  geom_line(
    linewidth = 1
  ) +
  
  # One panel for each nutrient
  facet_wrap(
    ~ component,
    ncol = 3,
    scales = "free_y"
  ) +
  
  # Log-style x-axis while retaining T = 0
  scale_x_continuous(
    trans = scales::pseudo_log_trans(base = 10),
    breaks = c(0, 1, 2, 3, 6, 9, 12, 24, 48, 96, 168, 336, 672)
  ) +
  
  labs(
    x = "Holding time (hours)",
    y = "Coefficient of variation (CV, %)",
    colour = "Site"
  ) +
  
  theme_bw() +
  
  theme(
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    legend.position = "bottom"
  )
