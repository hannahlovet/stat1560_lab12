source("bike_functions.R")
library(ggplot2)

#simulation settings
fleet_size <- 100
n_days <- 150
seed <- 3

#observation window
window_start <- "2022-02-15 00:00:00"
window_end <- "2022-02-22 00:00:00"

#simulation window
start_time <- "2022-02-22 00:00:00"
end_time <- "2022-02-23 00:00:00"

set.seed(seed)

#import data
data <- read.csv("data/sample_bike.csv")

#estimate arrival rates
rates <- estimate_arrival_rates(
  data,
  window_start,
  window_end
)

head(rates)

#generate initial bike placements
placements <- generate_placements(rates, fleet_size)

placements

#testing one day (simulated)
#set simulation window
start_time <- "2022-02-22 00:00:00"
end_time <- "2022-02-23 00:00:00"

arrivals <- simulate_arrivals(
  rates,
  start_time,
  end_time
)

head(arrivals)
nrow(arrivals)

#evaluate even placement
even_result <- evaluate_placement(
  arrivals,
  placements$station,
  placements$even
)

#evaluate demand-based placement
demand_result <- evaluate_placement(
  arrivals,
  placements$station,
  placements$demand
)

even_result$served
demand_result$served

#testing 150 days (simulation)
set.seed(seed)

results <- compare_placements(
  rates,
  placements,
  start_time,
  end_time,
  n_days
)

head(results)

#generating summary statistics
summary_results <- data.frame(
  placement = c("even", "demand-based"),
  mean_served = c(mean(results$even_served),
                  mean(results$demand_served)),
  mean_unserved = c(mean(results$even_unserved),
                    mean(results$demand_unserved)))

summary_results