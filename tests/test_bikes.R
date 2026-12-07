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

# small example of placement evaluation with 3 trips 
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
