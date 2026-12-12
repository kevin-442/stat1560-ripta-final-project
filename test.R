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
           avg_per_trip = demand_per_day / trips_per_day)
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

allocation

# one row per route-hour, one column per plan
info <- allocation %>%
  pivot_wider(names_from = plan, values_from = trips)

info

# check to see if  test
check <- info %>%
  group_by(Day.Type, hour) %>%
  summarise(current_total = sum(current),
            equal_total = sum(equal),
            proportional_total = sum(proportional),
            .groups = "drop")

check

all(check$equal_total == check$current_total)
all(check$proportional_total == check$current_total)

min(info$equal, info$proportional) # floor should be 1

