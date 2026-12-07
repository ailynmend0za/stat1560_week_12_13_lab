# loading libraries
library(readr)
library(dplyr)

# loading source R script
source("bike_functions.R")

# load clean trip data
raw_bikes <- read_csv("sample_bike.csv", show_col_types = FALSE)
cleaned_bikes <- clean_sample_bike(raw_bikes)

# define observation window across cleaned timestamps
min_time <- min(cleaned_bikes$start_time, na.rm = TRUE)
max_time <- max(cleaned_bikes$start_time, na.rm = TRUE)
window_start <- format(floor_date(min_time, unit = "day"), 
                       "%Y-%m-%d %H:%M:%S")
window_end   <- format(ceiling_date(max_time, unit = "day"), 
                       "%Y-%m-%d %H:%M:%S")

# estimate availability-adjusted hourly rates and fill NA rates
raw_rates <- estimate_arrival_rates(
  data = cleaned_bikes,
  window_start = window_start,
  window_end = window_end
)
sim_rates <- resolve_na_rates(raw_rates)

# build placement strategies (adjust fleet_size as needed)
stations <- sort(unique(c(cleaned_bikes$start_station, 
                          cleaned_bikes$end_station)))
stations <- stations[stations != "R"]
fleet_size <- length(stations) * 5L

placements <- list(
  even   = make_even_placement(stations, fleet_size),
  demand = make_demand_placement(stations, fleet_size, sim_rates)
)

# run 1-day check first, then full multi-day simulation
one_day_sim <- simulate_placements(
  placements = placements,
  rates = sim_rates,
  stations = stations,
  n_days = 1L,
  day_start = "2022-03-01 00:00:00",
  day_end   = "2022-03-02 00:00:00"
)
print(one_day_sim)

set.seed(40)
sim_results <- simulate_placements(
  placements = placements,
  rates = sim_rates,
  stations = stations,
  n_days = 150L,
  day_start = "2022-03-01 00:00:00",
  day_end   = "2022-03-02 00:00:00"
)

summary_table <- sim_results %>%
  group_by(placement) %>%
  summarise(
    avg_total_requests = mean(total_requests),
    avg_served = mean(served),
    avg_unserved = mean(unserved),
    service_rate = mean(ifelse
                        (total_requests > 0, served / total_requests, 1)),
    .groups = "drop"
  )

print(summary_table)
