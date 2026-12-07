# loading reusable bike-share functions from project
source("bike_functions.R")

# using clean_sample_bike()
# valid trip with leading/trailing spaces; hour = 9
# empty start_station (dropped)
# end_time before start_time (dropped)
bike_raw <- data.frame(
  X = 1:3,
  start_station = c(" A ", "", "B"),
  end_station   = c(" B", "A", "C"),
  start_time    = c("2022-02-16 09:00:00", "2022-02-16 010:00:00", 
                    "2022-02-16 11:00:00"),
  end_time      = c("2022-02-16 09:20:00", "2022-02-16 10:30:00", 
                    "2022-02-16 11:00:00"),
  stringsAsFactors = FALSE
)

bike_clean <- clean_sample_bike(bike_raw)
stopifnot(
  !("X" %in% names(bike_clean)),
  nrow(bike_clean) == 1L,
  bike_clean$start_station[1] == "A",
  bike_clean$end_station[1] == "B",
  bike_clean$hour[1] == 9L
)

# testing estimate_arrival_rates() and resolve_na_rates() 
# on a tiny 2-day window
# for 2 days (48 hours)
# (2022-02-16 00:00:00 to 2022-02-18 00:00:00)
# A -> B has 1 trip during hour 9, and B -> A has 1 trip during hour 9
tiny_trips <- data.frame(
  start_station = c("R", "A", "B"),
  end_station   = c("A", "B", "A"),
  start_time    = c("2022-02-15 23:00:00", "2022-02-16 08:00:00", 
                    "2022-02-16 09:30:00"),
  end_time      = c("2022-02-15 23:30:00", "2022-02-16 08:15:00", 
                    "2022-02-16 09:45:00"),
  stringsAsFactors = FALSE
)

tiny_rates <- estimate_arrival_rates(
  data = tiny_trips,
  window_start = "2022-02-16 00:00:00",
  window_end   = "2022-02-18 00:00:00"
)

hour9 <- tiny_rates[
  tiny_rates$origin == "A" & tiny_rates$destination == "B" & 
    tiny_rates$hour == 9,
]
stopifnot(
  nrow(hour9) == 1L,
  hour9$rate > 0
)

resolved_rates <- resolve_na_rates(tiny_rates)
stopifnot(!any(is.na(resolved_rates$rate)))

# placement helpers: even and demand-weighted allocation
stations_two <- c("A", "B")
even_inv <- make_even_placement(stations_two, fleet_size = 3L)
stopifnot(
  sum(even_inv) == 3L,
  all(even_inv >= 0L),
  identical(even_inv, c(A = 2L, B = 1L))
)

# A has rate 3 at hour 9
# B has rate 1 at hour 9
# with 4 bikes total: 3 bikes at A, 1 bike at B
new_tiny_rates <- data.frame(
  origin      = c("A", "B"),
  destination = c("B", "A"),
  hour        = c(9L, 9L),
  rate        = c(3.0, 1.0),
  stringsAsFactors = FALSE
)
demand_inv <- make_demand_placement(stations_two, fleet_size = 4L, 
                                    rates = new_tiny_rates)
stopifnot(
  sum(demand_inv) == 4L,
  identical(demand_inv, c(A = 3L, B = 1L))
)

# simulation: with A = 1, B = 0
# for request 1 (t = 15): A -> A
# A has 1 bike -> served (1); inv stays A = 1, B = 0
# for request 2 (t = 20): B -> A 
# B has 0 bikes -> unserved (1); inv stays A = 1, B = 0
# for request 3 (t = 35): A -> B 
# A has 1 bike -> served (2(;) inv becomes A = 0, B = 1
day_res <- evaluate_placement_day(
  start_inventory = c(A = 1L, B = 0L),
  requests = data.frame(
    origin       = c("A", "B", "A"),
    destination  = c("A", "A", "B"),
    arrival_time = c(10, 20, 35),
    stringsAsFactors = FALSE
  )
)

stopifnot(
  day_res$served == 2L,
  day_res$unserved == 1L,
  day_res$served + day_res$unserved == 3L,
  all(day_res$end_inventory >= 0L),
  sum(day_res$end_inventory) == 1L,
  identical(day_res$end_inventory, c(A = 0L, B = 1L))
)
