# a good practice is to load required packages at the start of every script
# so others know what packages are used

# read the all_sites data you save from Nutrient Stability Trial Compiled Dataframe (All Sites) and QAQC

# you can use ctrl + shift + R to create a section for each site
# Section in the script helps to navigate in your case

# Brisbane River ----------------------------------------------------------

#Brisbane River 

#plot the final graph
  
# Pull out Brisbane River + 7 analytes I care about
  brisbane_plot <- cv_data %>%
    filter(
      site == "brisbane river",
      component %in% c(
        "NOX-N",
        "PO4-P",
        "NH4-N",
        "TKN",
        "TKP",
        "DKN",
        "DKP"
      )
    )
  
 #calculate the ±20% acceptance range: initial baseline time = 0hrs.. nutrient concentration (mean of t=0 #1,2,3), in which 20% of this will be taken to calculate pseudo MOU 
  baseline_20 <- brisbane_plot %>%
    filter(holding_time == 0) %>%
    group_by(component) %>%
    summarise(
      initial_mean = mean(final_concentration, na.rm = TRUE),
      lower_20 = initial_mean * 0.80,
      upper_20 = initial_mean * 1.20,
      .groups = "drop"
    )
  
  # Add ±20% range to every observation
  brisbane_plot <- brisbane_plot %>%
    left_join(
      baseline_20,
      by = "component"
    )
  
  # Why do we log? A log scale spreads the early observations out while compressing the big gaps between the later holding times ie 2 weeks and 1 month
  
  # before starting because we are logging the time scale.. we need to deal with T=0 (log(0) issue)

  brisbane_plot <- brisbane_plot %>%
    mutate(
      holding_time_log = log1p(holding_time) #log1p because normal log(0) will be undefined. log1p() will allow to keep the T = 0 baseline on the graph.
    )


  #run the plot
  
  #choose which to be the x and y axes
  ggplot(
    brisbane_plot,
    aes(
      x = holding_time_log,
      y = final_concentration
    )
  ) +
    geom_ribbon( #creates the shaded area on the graph 
      aes(ymin = -Inf, ymax = lower_20), #shade red from the bottom of the graph to the start of lower ±20% range
      fill = "red",
      alpha = 0.15
    ) +
    geom_ribbon(
      aes(ymin = lower_20, ymax = upper_20), #shade green the area that is ±20% range
      fill = "green",
      alpha = 0.15
    ) +
    geom_ribbon(
      aes(ymin = upper_20, ymax = Inf),  #shade red from the top of the graph to the top of upper ±20% range
      fill = "red",
      alpha = 0.15
    ) +
    geom_line(
      aes(y = lower_20),
      linetype = "dashed" #draws a dashed horizontal line at your lower 20% limit to help distinguish the acceptable zone 
    ) +
    geom_line(
      aes(y = upper_20),
      linetype = "dashed" #do the same but for the upper limit
    ) +
    geom_errorbar( #these error bars represent the laboratory analytical measurement uncertainty
      aes(
        ymin = final_concentration - #lower uncertainty value
          final_concentration * uncertainty / 100, #100 because uncertainty is a %
        ymax = final_concentration + #upper uncertainty value
          final_concentration * uncertainty / 100
      ),
      width = 0.08 #horizontal length of the error bars
    ) +
    geom_point( #adds the actual data points
      aes(shape = factor(triplicate)), #each time point will have 3 points (triplicate), treat 1, 2 and 3 as categories rather than continuous numbers so that it can assign each a unique shape. 
      size = 2.5
    ) +
    facet_wrap( # Create a separate panel for each type of nutrient
      ~ component,# Make one graph for each component
      scales = "free", #Each nutrient graph will have its own y-axis and x-axis
      ncol = 3 #3 columns to display the panels
    ) +
    scale_x_continuous( #how to display the x axis
      breaks = log1p(c( #where to put the tick marks on the x axis however note the newly logged values hence log1p 
        0, 1, 2, 3, 6, 9, 12,
        24, 48, 96, 168, 336, 672
      )),
      labels = c( #whats written under the ticks : dont want to see the logged holding times but the original ones
        0, 1, 2, 3, 6, 9, 12,
        24, 48, 96, 168, 336, 672
      )
    ) +
    labs( #label x and y axes, label the legend for the triplicate shapes, label title and add subtitle 
      x = "logged Holding Time (hours)",
      y = "Concentration",
      shape = "Triplicate",
      title = "Brisbane River Nutrient Concentrations Across Holding Time",
      subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
    ) +
    theme_minimal() # apply the ggplot minimal theme, generate a clean scientific-looking graph.
  

  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #coochin
  
  #plot the final graph
  
  # Pick the site and the analytes of interest to plot
 coochin_plot <- cv_data %>%
    filter(
      site == "coochin",
      component %in% c(
        "NOX-N",
        "PO4-P",
        "NH4-N",
        "TKN",
        "TKP",
        "DKN",
        "DKP"
      )
    )
  
 
 #calculate ±20% acceptance range based on T= 0 mean nutrient concentration
  baseline_20 <- coochin_plot %>%
    filter(holding_time == 0) %>%
    group_by(component) %>%
    summarise(
      initial_mean = mean(final_concentration, na.rm = TRUE),
      lower_20 = initial_mean * 0.80,
      upper_20 = initial_mean * 1.20,
      .groups = "drop"
    )
  
  # Add ±20% range to every observation
coochin_plot <- coochin_plot %>%
    left_join(
      baseline_20,
      by = "component"
    )
  
  # log the holding time scale
  
coochin_plot <- coochin_plot %>%
    mutate(
      holding_time_log = log1p(holding_time) 
    )
  
  #run the main plot
  
  ggplot(
    coochin_plot,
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
      ~ component,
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
      x = "logged Holding Time (hours)",
      y = "Concentration",
      shape = "Triplicate",
      title = "Coochin Creek Nutrient Concentrations Across Holding Time",
      subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
    ) +
    theme_minimal() 



  
  
  
  
  
  
  
  
  
  
  #coochinspike
  
  
  #plot the final graph
  
  # Pick the site and the analytes of interest to plot
  coochinspike_plot <- cv_data %>%
    filter(
      site == "coochinspike",
      component %in% c(
        "NOX-N",
        "PO4-P",
        "NH4-N",
        "TKN",
        "TKP",
        "DKN",
        "DKP"
      )
    )
  
  
  #calculate ±20% acceptance range based on T= 0 mean nutrient concentration
  baseline_20 <- coochinspike_plot %>%
    filter(holding_time == 0) %>%
    group_by(component) %>%
    summarise(
      initial_mean = mean(final_concentration, na.rm = TRUE),
      lower_20 = initial_mean * 0.80,
      upper_20 = initial_mean * 1.20,
      .groups = "drop"
    )
  
  # Add ±20% range to every observation
  coochinspike_plot <- coochinspike_plot %>%
    left_join(
      baseline_20,
      by = "component"
    )
  
  # log the holding time scale
  
  coochinspike_plot <- coochinspike_plot %>%
    mutate(
      holding_time_log = log1p(holding_time) 
    )
  
  #run the main plot
  
  ggplot(
    coochinspike_plot,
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
      ~ component,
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
      x = "logged Holding Time (hours)",
      y = "Concentration",
      shape = "Triplicate",
      title = "Coochin Spiked With Ammonia Nutrient Concentrations Across Holding Time",
      subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
    ) +
    theme_minimal() 
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #enoggera
  
  
  #plot the final graph
  
  # Pick the site and the analytes of interest to plot
  enoggera_plot <- cv_data %>%
    filter(
      site == "enoggera",
      component %in% c(
        "NOX-N",
        "PO4-P",
        "NH4-N",
        "TKN",
        "TKP",
        "DKN",
        "DKP"
      )
    )
  
  
  #calculate ±20% acceptance range based on T= 0 mean nutrient concentration
  baseline_20 <- enoggera_plot %>%
    filter(holding_time == 0) %>%
    group_by(component) %>%
    summarise(
      initial_mean = mean(final_concentration, na.rm = TRUE),
      lower_20 = initial_mean * 0.80,
      upper_20 = initial_mean * 1.20,
      .groups = "drop"
    )
  
  # Add ±20% range to every observation
  enoggera_plot <- enoggera_plot %>%
    left_join(
      baseline_20,
      by = "component"
    )
  
  # log the holding time scale
  
  enoggera_plot <- enoggera_plot %>%
    mutate(
      holding_time_log = log1p(holding_time) 
    )
  
  #run the main plot
  
  ggplot(
    enoggera_plot,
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
      ~ component,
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
      x = "logged Holding Time (hours)",
      y = "Concentration",
      shape = "Triplicate",
      title = "Enoggera Nutrient Concentrations Across Holding Time",
      subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
    ) +
    theme_minimal() 
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #yarra 
  
  
  #plot the final graph
  
  # Pick the site and the analytes of interest to plot
yarra_plot <- cv_data %>%
    filter(
      site == "yarraphinni",
      component %in% c(
        "NOX-N",
        "PO4-P",
        "NH4-N",
        "TKN",
        "TKP",
        "DKN",
        "DKP"
      )
    )
  
  
  #calculate ±20% acceptance range based on T= 0 mean nutrient concentration
  baseline_20 <- yarra_plot %>%
    filter(holding_time == 0) %>%
    group_by(component) %>%
    summarise(
      initial_mean = mean(final_concentration, na.rm = TRUE),
      lower_20 = initial_mean * 0.80,
      upper_20 = initial_mean * 1.20,
      .groups = "drop"
    )
  
  # Add ±20% range to every observation
  yarra_plot <- yarra_plot %>%
    left_join(
      baseline_20,
      by = "component"
    )
  
  # log the holding time scale
  
  yarra_plot <- yarra_plot %>%
    mutate(
      holding_time_log = log1p(holding_time) 
    )
  
  #run the main plot
  
  ggplot(
    yarra_plot,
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
      ~ component,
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
      x = "logged Holding Time (hours)",
      y = "Concentration",
      shape = "Triplicate",
      title = "Yarraphinni Nutrient Concentrations Across Holding Time",
      subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
    ) +
    theme_minimal() 

  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
    
  #milli q 
  
  #plot the final graph
  
  # Pick the site and the analytes of interest to plot
  milliq_plot <- cv_data %>%
    filter(
      site == "milli q spiked",
      component %in% c(
        "NOX-N",
        "PO4-P",
        "NH4-N",
        "TKN",
        "TKP",
        "DKN",
        "DKP"
      )
    )
  
  
  #calculate ±20% acceptance range based on T= 0 mean nutrient concentration
  baseline_20 <- milliq_plot %>%
    filter(holding_time == 0) %>%
    group_by(component) %>%
    summarise(
      initial_mean = mean(final_concentration, na.rm = TRUE),
      lower_20 = initial_mean * 0.80,
      upper_20 = initial_mean * 1.20,
      .groups = "drop"
    )
  
  # Add ±20% range to every observation
  milliq_plot <- milliq_plot %>%
    left_join(
      baseline_20,
      by = "component"
    )
  
  # log the holding time scale
  
  milliq_plot <- milliq_plot %>%
    mutate(
      holding_time_log = log1p(holding_time) 
    )
  
  #run the main plot
  
  ggplot(
    milliq_plot,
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
      ~ component,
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
      x = "logged Holding Time (hours)",
      y = "Concentration",
      shape = "Triplicate",
      title = "Milli Q Spiked With Ammonia Nutrient Concentrations Across Holding Time",
      subtitle = "Triplicate measurements with laboratory measurement uncertainty and ±20% change from initial concentration"
    ) +
    theme_minimal() 
  
  
  
  
  
  