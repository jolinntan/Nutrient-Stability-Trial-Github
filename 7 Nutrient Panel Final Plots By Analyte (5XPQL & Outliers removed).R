rm(list = ls())
library(tidyverse)
library(ggplot2)

#ensure that cv_data is already filtered out the "Passed" concentrations that are >5PQL from "Coefficient Of Variance Calculations" tab 

cv_data <- cv_data_qaqc %>%
  filter(cv_qaqc == "PASS")

view(cv_data)

#remove outliers : add new rule 
#For each site × holding_time × component, there are 3 triplicates. 

# Rule : A triplicate will PASS if its lab uncertainty range overlaps with at least one of the other two triplicates. If its uncertainty range overlaps with neither of the other two, it FAILS and is removed from the graph.

# Triplicate uncertainty overlap rule
# ============================================================

# Calculate the uncertainty range for every individual concentration
cv_data_triplicate_qaqc <- cv_data %>%
  mutate(
    lower_uncertainty = final_concentration -
      final_concentration * uncertainty / 100,
    
    upper_uncertainty = final_concentration +
      final_concentration * uncertainty / 100
  ) %>%
  
  # Each group = one site's one analyte at one holding time
  group_by(site, component, holding_time) %>%
  
  mutate(
    
    # Check whether each concentration overlaps with
    # at least ONE of the other two triplicates
    triplicate_overlap = sapply( #sapply runs this code for every "i" triplicate value and generate the result (do each triplicate overlap? TRUE/FALSE)
      seq_along(final_concentration), #creates a sequence of numbers linked to each concentration (concentration 1,2,3)
      function(i) { #Takes each specific concentration triplicate and calls the entire thing "i"
        
        # The other triplicates
        other_indices <- setdiff( #if checking triplicate #1, compare it against #2 and #3. Same if were checking #2 then it will be compared against #1 and #3, etc
          seq_along(final_concentration),
          i
        )
        
        # Does this concentration's uncertainty range
        # overlap with either of the other ranges?
        any(
          lower_uncertainty[i] <=
            upper_uncertainty[other_indices] &
            upper_uncertainty[i] >=
            lower_uncertainty[other_indices]
        )
      }
    ),
    
    # PASS = overlaps with at least one other triplicate
    # FAIL = overlaps with neither other triplicate
    triplicate_qaqc = if_else(
      triplicate_overlap,
      "PASS",
      "FAIL"
    )
  ) %>%
  
  ungroup()


#generate table with FAILED triplicates (ie values that DID NOT overlap with any of the other 2 triplicates)
triplicate_failed <- cv_data_triplicate_qaqc %>%
  filter(triplicate_qaqc == "FAIL") %>%
  select(
    site,
    component,
    holding_time,
    triplicate,
    final_concentration,
    lower_uncertainty,
    upper_uncertainty,
    triplicate_qaqc
  ) %>%
  arrange(
    site,
    component,
    holding_time,
    triplicate
  )

View(triplicate_failed)

#save table as excel to put in appendix
write.xlsx(
  triplicate_failed,
  file = "~/Desktop/Triplicate_Failed_QAQC.xlsx",
  overwrite = TRUE
)


#REMOVE all of failed triplicates from the main data set
cv_data_clean <- cv_data_triplicate_qaqc %>%
  filter(triplicate_qaqc == "PASS")

all_plot <- cv_data_clean 

view(cv_data_clean)

#start plotting the graph

# Grouped By Analyte , All Sites Onto One Panel 
# One figure = one type of analyte, with all 6 sites shown
# ============================================================

# Select the 5 analytes of interest
all_plot <- cv_data_clean %>%
  filter(
    component %in% c(
      "NOX-N",
      "PO4-P",
      "NH4-N",
      "TKP",
      "DKP"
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
    size = 2.5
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
  labs(
    x = "Holding Time (hours)",
    y = "NOX-N Concentration (mg/L)",
    shape = "Triplicate",
    title = "NOX-N Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal()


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
    size = 2.5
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
  labs(
    x = "Holding Time (hours)",
    y = "NH4-N Concentration (mg/L)",
    shape = "Triplicate",
    title = "NH4-N Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal()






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
    size = 2.5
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
  labs(
    x = "Holding Time (hours)",
    y = "PO4-P Concentration (mg/L)",
    shape = "Triplicate",
    title = "PO4-P Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal()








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
    size = 2.5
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
  labs(
    x = "Holding Time (hours)",
    y = "TKP Concentration (mg/L)",
    shape = "Triplicate",
    title = "TKP Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal()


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
    size = 2.5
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
  labs(
    x = "Holding Time (hours)",
    y = "DKP Concentration (mg/L)",
    shape = "Triplicate",
    title = "DKP Concentrations Across Holding Time",
    subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
  ) +
  theme_minimal()





