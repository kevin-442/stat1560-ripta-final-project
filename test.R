library(tidyverse)
library(lubridate)

# 
# total_trips = nrow(trips)
# 
# Count proportion of trips by each route's share of boarding
# We can do demand-based distribution and equal distribution of trips

# Maybe add a floor to make sure no routes get 0 buses, even if they have
# a little amount of riders

# Estimate the amount of people (random) and simulate? Compare our models to 
# these simulations and see which one has the lowest spread between most and 
# least "cramped" buses?

# Optimal can be determined by highest number of boardings per trip (i guess)?

#' Find the amount of trips and boarding per day for each route and day type 
#' during a every hour of the day. 
#' 
#' @description 
#'
#' @param trips The cleaned trip data we get from clean_data.R, containing all 
#'    the variables we will be working with
#' 
#' @return A dataframe with the day type (Weekday or Weekend), number of 
#'    trips during that hour, number of boardings, trips per day (during the 
#'    hour), and demand per day for every Route and hour combination
route_info <- function (trips) {
  num_days <- trips %>% distinct(Date, Day.Type) %>% count(Day.Type, name = "n_days")
  
  trips %>%
    group_by(Route, Day.Type, hour) %>%
    summarise(num_trips = n(),
              boardings = sum(Boardings, na.rm = TRUE),
              .groups = "drop") %>%
    left_join(num_days, by = "Day.Type") %>%
    mutate(trips_per_day = num_trips / n_days, # the supply
           demand_per_day = boardings / n_days, # the demand
    ) 
}

route_info(trips)


# building the placement table
info <- route_info(trips) %>%
  mutate(current = round(trips_per_day)) %>%
  filter(current > 0)

groups <- distinct(info, Day.Type, hour)
allocation <- data.frame()

for (group in seq_len(nrow(groups))) {
  # routes running in this day type and hour
  this <- info %>% 
    filter(Day.Type == groups$Day.Type[group], hour == groups$hour[group])
  
  # print(this)
  
  routes <- unique(this$Route)
  num_route <- length(routes)
  fleet_size <- sum(this$current)
  
  # equal split
  even <- rep(fleet_size %/% num_route, num_route) +
    as.numeric(1:num_route <= fleet_size %% num_route)
  names(even) <- routes
  
  # expected boardings per day for each route
  weight <- sapply(routes, function(r) sum(this$demand_per_day[this$Route == r]))
  
  # demand-based split with a floor of 1
  if (sum(weight) == 0) {
    demand <- even
  } else {
    extra <- fleet_size - num_route # how much we can distribute (give everyone 1)
    ideal <- extra * weight / sum(weight)
    demand <- floor(ideal)
    left <- extra - sum(demand)
    if (left > 0) {
      top <- order(ideal - demand, decreasing = TRUE)[1:left]
      demand[top] <- demand[top] + 1
    }
    demand <- demand + 1 # add 1 to all demands
  }
  
  current <- this$current
  names(current) <- this$Route
  
  placements <- list(current = current[routes], equal = even, proportional = demand)
  
  # store one row per route and plan
  for (placement in names(placements)) {
    allocation <- rbind(allocation, data.frame(
      Day.Type = groups$Day.Type[group],
      hour = groups$hour[group], 
      Route = routes,
      plan = placement,
      trips = as.numeric(placements[[placement]]),
      demand_per_day = this$demand_per_day[match(routes, this$Route)]))
  }
}

# allocation

# one row per route-hour, one column per plan
info <- allocation %>%
  pivot_wider(names_from = plan, values_from = trips)

# info

# check to see if allocations all have the same number of buses 
check <- info %>%
  group_by(Day.Type, hour) %>%
  summarise(current_total = sum(current),
            equal_total = sum(equal),
            proportional_total = sum(proportional),
            .groups = "drop")

all(check$equal_total == check$current_total) # should be true
all(check$proportional_total == check$current_total) # should be true

min(info$equal, info$proportional) # check that minimum buses should be 1

make_schedule <- function(info, day_type, plan, routes) {
  info %>%
    filter(Day.Type == day_type) %>%
    mutate(Route, hour, n = .data[[plan]]) %>%
    uncount(n, .remove = FALSE, .id = "k") %>%
    
    # equally distributes the buses within the hour, based on the number of bus
    mutate(time = hour + (k - 0.5) / n, 
           rid = match(Route, routes),
           key = rid * 1000 + time) %>% # sorts all buses from all routes
    arrange(key)
}

make_schedule(info, "Weekday", "equal", sort(unique(info$Route)))

draw_passengers <- function(h, routes) { # h is filtered to 1 day type
  # generates number of passengers for every row based off the demand per day
  n <- rpois(nrow(h), h$demand_per_day) 
  idx <- rep(seq_len(nrow(h)), n)
  
  tibble(rid = match(h$Route[idx], routes),
         # each passenger in an hour is randomly distributed (uniform) across the hour
         t = h$hour[idx] + runif(length(idx))) %>%
    
    mutate(key = rid * 1000 + t) # orders the arrival of passengers 
}

score_plan <- function(passengers, bus_sched) {
  num_bus <- nrow(bus_sched)
  next_bus <- findInterval(passengers$key, bus_sched$key) + 1
  
  j <- pmin(next_bus, num_bus) 
  # we miss the bus if the next bus is after the last bus (num_bus)
  # or if next_bus isn't on their own route
  catch_bus <- (next_bus <= num_bus) & (bus_sched$rid[j] == passengers$rid)
  
  # minutes a passenger had to wait
  wait_min <- (bus_sched$key[j] - passengers$key) * 60
  
  loads <- tabulate(next_bus[catch_bus], nbins = num_bus) # passengers boarding each bus
  
  data.frame(
    num_pass = nrow(passengers),
    missed = sum(!catch_bus),
    mean_wait = mean(wait_min[catch_bus]),
    p90_wait = unname(quantile(wait_min[catch_bus], 0.9)),
    max_load = max(loads),
    sd_load = sd(loads))
}

# === Work in Progress ==== 

#' ... [finish]
#' 
#' @description ... 
#'
#' @param info A dataframe containing the demand per day and number of buses 
#'    allocated by different plans for every Route, hour, and day type
#' @param day_type The day type we want to look at, Weekday (default) or Weekend
#' @param n_days The number of days we want to simulate, positive integer
#' @param plan_names A list of the name of the allocation plans we want to simulate.
#'    By default, the plans are the current allocation of buses, an equal allocation
#'    of buses, and a allocation proportional to the demand at each Route during
#'    each hour of the day (separated by day type)
#' 
#' @returm ... 
simulate_waits <- function(info, day_type = "Weekday", n_days = 100,
                           plan_names = c("current", "equal", "proportional")) {
  routes <- sort(unique(info$Route))
  h <- filter(info, Day.Type == day_type)
  scheds <- lapply(setNames(plan_names, plan_names),
                   function(p) make_schedule(info, day_type, p, routes))
  results <- data.frame()
  for (day in 1:n_days) {
    pax <- draw_passengers(h, routes)
    for (p in plan_names) {
      results <- rbind(results,
                       data.frame(day = day, plan = p, score_plan(pax, scheds[[p]])))
    }
  }
  results
}

## check later ## 

# trips_per_hour <- trips %>%
#   count(Day.Type, hour) %>%
#   left_join(distinct(trips, Date, Day.Type) %>% count(Day.Type, name = "n_days"),
#             by = "Day.Type") %>%
#   mutate(trips_per_day = n / n_days)

set.seed(1560)
sims <- simulate_waits(info, day_type = "Weekday", n_days = 100)

sims %>%
  group_by(plan) %>%
  summarise(mean_wait = mean(mean_wait), p90_wait = mean(p90_wait),
            max_load = mean(max_load), sd_load = mean(sd_load), 
            missed = mean(missed))

# paired comparison on the same days, difference between current and proportional
paired <- sims %>%
  select(day, plan, mean_wait) %>%
  pivot_wider(names_from = plan, values_from = mean_wait) %>%
  mutate(diff = current - proportional)
t.test(paired$diff)

# paired comparison on the same days, difference between equal and proportional allocation
paired <- sims %>%
  select(day, plan, mean_wait) %>%
  pivot_wider(names_from = plan, values_from = mean_wait) %>%
  mutate(diff = equal - proportional)
t.test(paired$diff)
