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
data <- read.csv("~/Desktop/stat1560_lab12/data/sample_bike.csv")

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

#calculating confidence interval
#calculate daily difference
results <- results %>%
  mutate(difference = demand_served - even_served)

#mean difference
mean(results$difference)

#paired t-test and confidence interval
test_results <- t.test(results$demand_served,
                       results$even_served,
                       paired = TRUE)

test_results

#create confidence interval dataframe
confidence_interval <- data.frame(
  mean_difference = mean(results$difference),
  lower = test_results$conf.int[1],
  upper = test_results$conf.int[2]
)

confidence_interval

#visualization of results
placement_plot <- ggplot(summary_results,
                         aes(x = placement, y = mean_served, fill = placement)) +
  geom_col() +
  labs(title = "comparison of bike placements",
       x = "placement type",
       y = "mean requests served each day") +
  theme_minimal()

placement_plot

#recommend placement based on mean requests served
if (mean(results$difference) > 0) {
  print("recommend demand-based placement")
} else if (mean(results$difference) < 0) {
  print("recommend even placement")
} else {
  print("both placements are recommended")
}

summary_results
confidence_interval
test_results