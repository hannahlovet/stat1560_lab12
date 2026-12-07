#small example of estimated rates
small_rates <- data.frame(
  origin = c("A", "A", "B"),
  destination = c("B", "B", "A"),
  hour = c(8, 9, 10),
  rate = c(2, 3, 1)
)

#generate placements with 10 bikes
small_placements <- generate_placements(
  small_rates,
  10
)

small_placements


# small example of same station rates
same_station_rates <- data.frame(
  origin = c("A", "B"),
  destination = c("A", "B"),
  hour = c(8, 9),
  rate = c(2, 3)
)

#generate placements with 10 bikes for same station trips
same_station_placements <- generate_placements(
  same_station_rates,
  10
)

same_station_placements

#also added a small example

#small example
small_arrivals <- data.frame(
  origin = c("A", "A", "B"),
  destination = c("B", "B","A"),
  arrival_time = as.POSIXct(c(
    "2026-12-02 08:00:00",
    "2026-12-02 09:00:00",
    "2026-12-02 10:00:00"))
)

small_result <- evaluate_placement(
  small_arrivals,
  c("A", "B"),
  c(2, 0)
)

small_result

#example where a station runs out of bikes
empty_result <- evaluate_placement(
  small_arrivals,
  c("A", "B"),
  c(1, 1)
)

empty_result

#estimate arrival rates
rates <- estimate_arrival_rates(data,
                                "2022-02-15 00:00:00",
                                "2022-02-22 00:00:00")

head(rates)

#generate initial bike placements
fleet_size <- 100
placements <- generate_placements(rates, fleet_size)

#testing one day (simulated)
#set simulation window
start_time <- "2022-02-22 00:00:00"
end_time <- "2022-02-23 00:00:00"

set.seed(3)

arrivals <- simulate_arrivals(
  rates,
  start_time,
  end_time
)

head(arrivals)
nrow(arrivals)

#testing 150 days (simulation)
results <- compare_placements(
  rates,
  placements,
  start_time,
  end_time,
  150
)

head(results)