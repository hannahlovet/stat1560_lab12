# import packages and set seed 

library(dplyr)
library(tidyr)
library(lubridate)
set.seed(1560)

#' Estimate hourly customer arrival rates
#'
#' Estimates customer arrival rates for each hour, start station, 
#' and end station, adjusting the observed trip rates based on 
#' bike availability at the start station.
#'
#' @param data A data frame containing start_station, end_station,
#' start_time, and end_time. Rebalancing events are given by "R"
#' @param window_start The start of the observation window
#' @param window_end The end of the observation window
#'
#' @return A data frame with one row for each start/end/hour
#' combination, containing the columns origin, destination,
#' hour, observed_rate, availability, and rate.
#' If no trips are observed, observed_rate is 0.
#' If availability is 0, the estimated rate is NA.
#'   
estimate_arrival_rates <- function(data, window_start, window_end) {
  
  # cleaning the data
  
  data <- data %>%
    mutate(
      start_station = as.character(start_station),
      end_station = as.character(end_station),
      start_time = as.POSIXct(start_time, tz = "UTC"),
      end_time = as.POSIXct(end_time, tz = "UTC")
    )
  
  window_start = as.POSIXct(window_start, tz = "UTC")
  window_end = as.POSIXct(window_end, tz = "UTC")
  
  n_days <- as.numeric(difftime(
    window_end, window_start, units = "days"))
  
  # check for missing values
  if (anyNA(data$start_station) |
      anyNA(data$end_station) |
      anyNA(data$start_time) |
      anyNA(data$end_time)) {
    stop("Missing values in input data")
  }
  
  # check that the window consists of complete days
  if (is.na(n_days) |
      n_days <= 0 |
      n_days != floor(n_days) |
      format(window_start, "%H:%M:%S") != "00:00:00" |
      format(window_end, "%H:%M:%S") != "00:00:00") {
    stop("Observation window must consist of complete days")
  }
  
  # find all stations
  
  all_stations <- unique(c(data$start_station, data$end_station))
  # remove rebalancing rows 
  all_stations <- all_stations[all_stations != "R"]
  
  # check that there is at least one station
  if (length(all_stations) == 0) {
    stop("No stations found in input data")
  }
  
  # calculate x_hat
  
  observed_trips <- data %>%
    filter(start_station != "R", 
           end_station != "R",
           start_time >= window_start,
           start_time < window_end) %>%
    mutate(hour = hour(start_time))  %>%
    group_by(origin = start_station, #s
             destination = end_station, #t
             hour #h
    ) %>%
    summarise(observed_rate = n() / n_days) %>% # x_hat
    ungroup()
  
  # build events table (from week 10)
  
  events <- data %>%
    mutate(
      original_row = row_number(),
      is_rebalancing = 
        start_station == "R" | 
        end_station == "R"
    ) %>%
    pivot_longer(
      cols = c(start_station, end_station),
      names_to = "direction",
      values_to = "station"
    ) %>%
    filter(station != "R")
  
  # initialize event info
  events$time <- events$start_time
  events$inventory_change <- -1
  events$event_type <- "C"
  events$event_order <- 2
  
  for (i in 1:nrow(events)) {
    
    # if arrival
    if (events$direction[i] == "end_station") {
      events$time[i] <- events$end_time[i]
      events$inventory_change[i] <- 1
      events$event_order[i] <- 3
    }
    
    # if rebalancing event
    if (events$is_rebalancing[i]) {
      
      events$event_type[i] <- "R"
      
      if (events$inventory_change[i] == 1) {
        events$event_order[i] <- 1
      } else {
        events$event_order[i] <- 4
      }
    }
  }
  
  # sort and select cols
  event_table <- events %>%
    filter(time < window_end) %>%
    select(station, time, inventory_change, event_type, 
           event_order, original_row)
  
  # insert hourly placeholders
  
  hour_bounds <- seq(from = window_start, to = window_end, by = "hour")
  
  placeholders <- data.frame()
  
  for (s in all_stations) {
    
    station_placeholders <- data.frame(
      station = s,
      time = hour_bounds,
      inventory_change = 0,
      event_type = "P",
      event_order = 5,
      original_row = 0
    )
    
    placeholders <- rbind(placeholders, station_placeholders) # append rows
  }
  
  # add placeholders to the events table
  event_table <- rbind(event_table, placeholders) %>%
    arrange(time, event_order, original_row)
  
  # track inventories (week 10)
  
  counts <- rep(0, length(all_stations))
  names(counts) <- all_stations
  
  history <- event_table
  history$inventory <- integer(nrow(history))
  
  # update station inventories
  for (i in 1:nrow(history)) {
    station <- history$station[i]
    
    counts[station] <- counts[station] +
      history$inventory_change[i]
    
    history$inventory[i] <- counts[station]
  }
  
  # check for negative inventories
  if (any(history$inventory < 0)) {
    stop("Negative station inventory detected")
  }
  
  # find alpha_hat
  
  availability_table <- history %>%
    group_by(station) %>%
    mutate(
      next_avail_time = lead(time),
      duration = as.numeric(difftime(
        next_avail_time, time, units = "mins"
      ))
    ) %>%
    ungroup() %>%
    filter(time >= window_start,
           time < window_end) %>%
    mutate(
      hour = hour(time),
      available_minutes = if_else(inventory > 0, duration, 0)
    ) %>%
    group_by(origin = station, hour) %>%
    summarise(
      availability = sum(available_minutes) / (60 * n_days)
    ) %>%
    ungroup()
  
  # combine x_hat and alpha_hat
  
  all_combinations <- merge(
    availability_table,
    data.frame(destination = all_stations),
    by = NULL
  ) # every combo of s/t/h
  
  rates <- all_combinations %>%
    left_join(
      observed_trips,
      by = c("origin", "destination", "hour")
    ) %>% 
    # adds observed rate col, 
    # NA for trips that are not observed, so change to 0
    mutate(
      observed_rate = if_else(
        is.na(observed_rate), 0, observed_rate
      ),
      rate = if_else(
        availability == 0,
        NA,
        observed_rate / availability
      )
    ) %>%
    select(origin, destination, hour,
           observed_rate, availability, rate) %>%
    arrange(origin, destination, hour)
  
  return(rates)
  
}


#' Simulate Customer Arrivals Using Thinning
#' 
#' Simulates customer arrivals for each origin/destination
#' station pair using hourly arrival rates and the thinning
#' algorithm for a nonhomogeneous Poisson process.
#'
#' @param rates A dataframe containing origin, destination,
#' hour, and rate, returned by estimate_arrival_rates()
#' 
#' @param start_time Start of the simulation window
#' @param end_time End of the simulation window 
#'
#' @return A dataframe containing origin, destination, and
#' arrival_time for each simulated customer request,
#' sorted by arrival_time. Returns an empty dataframe
#' if no arrivals occur.

simulate_arrivals <- function(rates, start_time, end_time) {
  
  # convert timestamps to POSIXct 
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  
  # input checks
  if (is.na(start_time) | is.na(end_time) |
      end_time < start_time) {
    stop("Invalid window")
  }
  
  # remove missing rate rows from analysis - hannah edit diff from og code 
  filter(!is.na(rates$rate))
  
  if (any(rates$rate < 0)) {
    stop("Invalid arrival rates")
  }
  
  # create empty arrival table
  arrivals <- data.frame(
    origin = character(),
    destination = character(),
    arrival_time = as.POSIXct(character(), tz = "UTC")
  )
  
  # find unique station pairs
  station_pairs <- rates %>%
    select(origin, destination) %>% 
    distinct()
  
  # return empty arrivals df if no station pairs
  if (nrow(station_pairs) == 0) {
    return(arrivals)
  }
  
  # loop through each station pair
  for (i in 1:nrow(station_pairs)) {
    
    s <- station_pairs$origin[i]
    t <- station_pairs$destination[i]
    
    pair_rates <- rates %>%
      filter(origin == s, destination == t)
    
    # find maximum hourly rate
    M <- max(pair_rates$rate)
    
    # skip pairs with zero rate
    if (M == 0) {
      next # same as continue, skips to next iteration
    }
    
    # generate candidate arrival times
    candidate_times <- as.POSIXct(character(), tz = "UTC")
    candidate_time <- start_time
    
    while(TRUE) {
      
      # draw exponential waiting time
      waiting_time <- rexp(1, rate = M)
      
      # advance time (convert hours to seconds)
      candidate_time <- candidate_time + (waiting_time * 3600)
      
      # stop if outside simulation window
      if (candidate_time >= end_time) {
        break
      }
      
      # store candidate time
      candidate_times <- c(candidate_times, candidate_time)
    }
    
    # accept or reject candidate arrivals
    if (length(candidate_times) > 0) {
      
      for (j in 1:length(candidate_times)) {
        
        u <- candidate_times[j]
        
        # find rate for candidate's hour
        h <- hour(u)
        hourly_rate <- pair_rates$rate[pair_rates$hour == h]
        
        # calculate acceptance probability
        acceptance_probability <- hourly_rate / M
        
        # draw uniform random number
        U <- runif(1)
        
        if (U < acceptance_probability) {
          
          # add accepted arrival
          new_arrival <- data.frame(
            origin = s,
            destination = t,
            arrival_time = u
          )
          
          arrivals <- rbind(arrivals, new_arrival)
        }
      }
    }
  }
  
  # sort by arrival time
  arrivals <- arrivals %>%
    arrange(arrival_time)
  
  return(arrivals)
}


#' Generate placement function
#' 
#' @param arrivals dataframe containing origin, destination,
#' arrival_time, and whether the trip actually occurred
#' based on bike availability for each simulated customer request
#' this is the dataframe that's outputted by the simulate function
#' 
#' @return a dataframe containing station name and number of 
#' recommended bikes to be placed 
#' 
#' if the availabilty rate is NA, we will remove the row 

generate_placements <- function(arrivals) {
  arrivals %>%
  filter(!is.na(arrivals$rate)) %>%
    rbind(arrivals, event_table) %>%
    mutate(occurred = ifelse(event_table$inventory > 0, 
                             TRUE,
                             FALSE))
    return(rates = data.frame(arrivals))}

#' Generate placement function with arrival column removed
#'
#' @param rates dataframe that contains estimated hourly arrival rates
#' @param fleet_size the total number of available bikes
#'
#' @return dataframe containing station names and the number of bikes for even and 
#' demand-based placements

generate_placements <- function(rates, fleet_size) {
  
  #find all stations
  all_stations <- sort(unique(c(rates$origin,
                                rates$destination)))
  
  #calculate total demand using simulated arrivals
  placements <- rates %>%
    group_by(origin) %>%
    summarise(total_demand = n()) %>%
    rename(station = origin)
  
  #include stations with no arrivals
  placements <- data.frame(station = all_stations) %>%
    left_join(placements, by = "station") %>%
    mutate(total_demand = replace_na(total_demand, 0))
  
  #even placement
  placements$even <- floor(fleet_size / length(all_stations))
  
  remaining <- fleet_size - sum(placements$even)
  
  if (remaining > 0) {
    placements$even[1:remaining] <-
      placements$even[1:remaining] + 1
  }
  
  #demand-based placement
  if (sum(placements$total_demand) == 0) {
    placements$demand <- placements$even
  } else {
    placements <- placements %>%
      mutate(
        exact = fleet_size * total_demand / sum(total_demand),
        demand = floor(exact),
        remainder = exact - demand
      ) %>%
      arrange(desc(remainder))
    
    remaining <- fleet_size - sum(placements$demand)
    
    if (remaining > 0) {
      placements$demand[1:remaining] <-
        placements$demand[1:remaining] + 1
    }
  }
  
  return(placements %>%
           select(station, even, demand) %>%
           arrange(station))
}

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

#made this function evaluate_placement to determine if a request was served
#based on the inventory at origin station

#' Evaluate placement function
#'
#' @param arrivals dataframe containing simulated customer requests
#' @param stations vector of station names
#' @param bikes vector containing initial bike counts
#'
#' @return list containing served and unserved requests,
#' final inventory, and updated arrivals dataframe

evaluate_placement <- function(arrivals, stations, bikes) {
  
  #sort arrivals by time
  arrivals <- arrivals %>%
    arrange(arrival_time)
  
  #create bike/station inventory
  counts <- bikes
  names(counts) <- stations
  
  #create the occurred column
  arrivals$occurred <- rep(FALSE, nrow(arrivals))
  
  #track inventory
  if (nrow(arrivals) > 0) {
    for (i in 1:nrow(arrivals)) {
      
      s <- arrivals$origin[i]
      t <- arrivals$destination[i]
      
      if (counts[s] > 0) {
        counts[s] <- counts[s] - 1
        counts[t] <- counts[t] + 1
        arrivals$occurred[i] <- TRUE
      }
    }
  }
  
  return(list(
    served = sum(arrivals$occurred),
    unserved = sum(!arrivals$occurred),
    final_inventory = counts,
    arrivals = arrivals
  ))
}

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

#' comparing placements over multiple simulated days
#'
#' @param rates dataframe containing estimated arrival rates
#' @param placements dataframe containing initial bike placements
#' @param start_time start of simulation window
#' @param end_time end of simulation window
#' @param n_days number of simulated days
#'
#' @return dataframe containing served and unserved requests for each placement and 
#' each simulated day

compare_placements <- function(rates, placements, start_time, end_time, n_days) {
  #creating empty results dataframe
  results <- data.frame(
    day = 1:n_days,
    even_served = rep(0, n_days),
    even_unserved = rep(0, n_days),
    demand_served = rep(0, n_days),
    demand_unserved = rep(0, n_days)
  )
  
  for (i in 1:n_days) {
    #simulate customer requests
    arrivals <- simulate_arrivals(rates, start_time, end_time)
    #evaluate even placement
    even <- evaluate_placement(arrivals, placements$station, placements$even)
    #evaluate demand-based placement
    demand <- evaluate_placement(arrivals, placements$station, placements$demand)
    #store results
    results$even_served[i] <- even$served
    results$even_unserved[i] <- even$unserved
    results$demand_served[i] <- demand$served
    results$demand_unserved[i] <- demand$unserved
  }
  return(results)
}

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