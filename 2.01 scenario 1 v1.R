
# Set parameters
  years <- 1000
  annual_prob <- 0.0001 
  # .01 means once in a hundred year, .0001 means once in 10,000 years
  n_simulations <- 1000

# Analytical solution (exact)
  cumulative_prob_analytical <- 1 - (1 - annual_prob)^(1:years)

# Monte Carlo simulation
  set.seed(123)  # For reproducibility

# Simulate many populations
  simulation_results <- replicate(n_simulations, {
    # For each population, find the year of extinction (if any)
    extinct_year <- which(runif(years) < annual_prob)[1]
    if (is.na(extinct_year)) extinct_year <- Inf
    extinct_year
  })
 
# Histogram of cumulative probabilities (with not going extinct probability at 1000+10)
  sim_df <- as.data.frame(simulation_results) %>% rename(year_extinct=simulation_results)
  sim_df$year_extinct <- ifelse(is.infinite(sim_df$year_extinct), years+10, sim_df$year_extinct)
  ggplot(sim_df, aes(x = year_extinct)) +geom_histogram() +
    theme_classic()
  
# Calculate cumulative probability for each year
  cumulative_prob_simulated <- sapply(1:years, function(year) {
    mean(simulation_results <= year)
  })

  results <- data.frame(year = 1:years,
    analytical = cumulative_prob_analytical,
    simulated = cumulative_prob_simulated)

#  Graph cumulative probability of extinction over time
  cumulative_risk_graph <- ggplot(results, aes(x = year)) +
    geom_line(aes(y = analytical, color = "Analytical"), linewidth = 1.4) +
    geom_line(aes(y = simulated, color = "Simulated"), linewidth = 1.8, alpha = 0.7) +
    labs(x = "Years", y = "Cumulative probability of extinction",
         color = "") +   
    theme_minimal() +
    scale_x_continuous(breaks = seq(0, 1000, by = 100)) +
    # Place a tick every 50 units on the y-axis
    scale_y_continuous(labels = scales::percent, breaks = seq(0, .1, by = .01)) +
    theme(legend.position = "bottom")+
    theme(axis.text = element_text(size = 13)) # For both x and y axis
  cumulative_risk_graph
  ggsave(filename = paste0(figs, "/Cumulative extinction prob.png"), 
         plot = cumulative_risk_graph, width = 7,
         height = 5, dpi = 300)
  
# So the probability is almost 10%. If ten years of global GDP
# is $1,000 trillion (suppose- what are the numbers?)
# then what is the expected value of the loss, assuming the maximum loss
# from extinction (!) is the GDP loss from those 10 years.
  total_gdp = 1000000000000000
  expected_loss = max(cumulative_prob_analytical)*total_gdp
  paste('$',formatC(expected_loss, big.mark=',', format = 'f'))
  # use package scales
  label_dollar(scale_cut = cut_short_scale())(expected_loss)
  
# Now suppose there were X independent sources of risk  
  X = 5 # Number of independent risks
  # Analytical solution (exact)
  cumulative_prob_analytical <- 1 - (1 - X*annual_prob)^(1:years)
  
  # Monte Carlo simulation
  set.seed(123)  # For reproducibility
  
  # Simulate many populations
  simulation_results <- replicate(n_simulations, {
    # For each population, find the year of extinction (if any)
    extinct_year <- which(runif(years) < X*annual_prob)[1]
    if (is.na(extinct_year)) extinct_year <- Inf
    extinct_year
  })
  
  # Calculate cumulative probability for each year (10 risks)
  cumulative_prob_simulated <- sapply(1:years, function(year) {
    mean(simulation_results <= year)
  })
  
  results <- data.frame(year = 1:years,
                        analytical = cumulative_prob_analytical,
                        simulated = cumulative_prob_simulated)
  
#  Graph cumulative probability of extinction over time (X risks)
  ggplot(results, aes(x = year)) +
    geom_line(aes(y = analytical, color = "Analytical"), linewidth = 1) +
    geom_line(aes(y = simulated, color = "Simulated"), linewidth = 0.5, alpha = 0.7) +
    labs(title = glue("Cumulative probability of extinction over time, ", {X} , " risks"),
         subtitle = "Annual extinction probability = 0.0001",
         x = "Years", y = "Cumulative probability of extinction",
         color = "") +   
    theme_minimal() +
    scale_y_continuous(labels = scales::percent) +
    theme(legend.position = "bottom")
  