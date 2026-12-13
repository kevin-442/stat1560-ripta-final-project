library(tidyverse)
library(lubridate)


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

#' Summarize trips and boardings by route, day type, and hour
#' 
#' @description Counts scheduled trips and boardings for each route, day type, 
#'    and hour, and converts those totals into average daily values
#'
#' @param trips The cleaned trip data we get from clean_data.R, containing all 
#'    the variables we will be working with (Date, Route, Trip,
#'    Day.Type, hour, and Boardings)
#' 
#' @return A dataframe with one row per every Route, Day.Type, and hour
#'    combination. Each row will contain the variables we grouped by and 
#'    the number of trips (num_trips), the number of boardings (boardings), the
#'    number of days (n_days), the number of trips per day, and the number of 
#'    boardings per day (demand_per_day)
route_info <- function (trips) {
  num_days <- trips %>% 
    distinct(Date, Day.Type) %>% 
    count(Day.Type, name = "n_days")
  
  trips %>%
    group_by(Route, Day.Type, hour) %>%
    summarise(num_trips = n(),
              boardings = sum(Boardings, na.rm = TRUE),
              .groups = "drop") %>%
    left_join(num_days, by = "Day.Type") %>%
    mutate(trips_per_day = num_trips / n_days, # the supply, trips per day
           demand_per_day = boardings / n_days, # the demand, boardings per day
    ) 
}

# route_info(trips)

#' Allocate trips across routes (using set different methods)
#' 
#' @description Builds a route by hour allocation table for the current, equal,
#'    proportional, and greedy allocation plans within each day type
#'
#' @param trips The trip data we get after cleaning (input to route_info)
#' 
#' @return A dataframe with one row per route, day type, and hour. Each row will
#'   contain Day.Type, hour, Route, and demand_per_day, along with one column
#'   for each allocation plan we decide to use (number of buses given by plan)
allocate_buses <- function(trips) {
  info <- route_info(trips) %>%
    mutate(current = round(trips_per_day)) %>%
    filter(current > 0)
  
  info %>%
    group_split(Day.Type, hour) %>%
    map_dfr(allocate_group) %>%
    pivot_wider(names_from = plan, values_from = trips)
}

#' Split a fixed number of trips (buses) equally across routes
#'
#' @description Assigns each route the same number of trips, distributing any 
#'    remainder one trip at a time in the order they appear in routes
#'
#' @param fleet_size The total number of buses to allocate, a nonnegative integer
#' @param routes A vector containing the routes that will receive trips
#'
#' @return A vector of allocations, named with the corresponding routes.
#'    The number of buses should sum up to fleet_size 
equal_split <- function(fleet_size, routes) {
  num_route <- length(routes)
  even <- rep(fleet_size %/% num_route, num_route) +
    as.numeric(seq_len(num_route) <= fleet_size %% num_route)
  names(even) <- routes
  even
}

#' Split a fixed number of trips in proportion to passenger demand
#'
#' @description Assigns each route the number of trips proportional to their 
#'    demand, making sure to assign at least one trip to each route
#'
#' @param fleet_size The total number of buses to allocate, a nonnegative integer
#' @param routes A vector containing the routes that will receive trips
#' @param weight A vector containing the demand weight (positive numbers) for
#'    each route, in the same order as they appear in routes
#' @param fallback A vector to return, usually equal split, when the weights 
#'    sum to zero
#'
#' @return A vector containing the number of trips allocated to each route, in 
#'  the same order as they appear in routes 
demand_split <- function(fleet_size, routes, weight, fallback) {
  if (sum(weight) == 0) return(fallback)
  
  extra <- fleet_size - length(routes)      # what's left after giving everyone 1
  ideal <- extra * weight / sum(weight)
  demand <- floor(ideal)
  left <- extra - sum(demand)
  if (left > 0) {                           # largest-remainder rounding
    top <- order(ideal - demand, decreasing = TRUE)[seq_len(left)]
    demand[top] <- demand[top] + 1
  }
  demand + 1
}

#' Split a fixed number of trips using a greedy method to minimize total wait time
#'
#' @description Starts by assigning one trip to each route, then repeatedly assigns the
#'    next trip to the route with the largest current marginal score.
#'
#' @param fleet_size The total number of buses to allocate, a nonnegative integer
#' @param routes A vector containing the routes that will receive trips
#' @param weight A vector containing the demand weight (positive numbers) for
#'    each route, in the same order as they appear in routes
#' @param fallback A vector to return, usually equal split, when the weights 
#'    sum to zero
#'
#' @return A vector containing the number of trips allocated to each route, in 
#'  the same order as they appear in routes 
greedy_split <- function(fleet_size, routes, weight, fallback) {
  if (sum(weight) == 0) return(fallback)
  
  alloc <- rep(1, length(routes))
  names(alloc) <- routes
  
  for (i in seq_len(fleet_size - length(routes))) {
    gain <- weight / (alloc * (alloc + 1))
    best <- which.max(gain)
    alloc[best] <- alloc[best] + 1
  }
  alloc
}

#' allocate buses for one day.type
#' 
#' Create allocation plans for one day type/hour group
#' 
#' @description Calculates the current, equal, demand-proportional, and greedy 
#'    allocations for the routes represented in a single day-type/hour group
#'    
#' @param this A data frame containing the rows for one Day.Type and one
#'    hour, with at least Day.Type, hour, Route, current, and
#'    demand_per_day columns. Each row should represent one route
#'    
#' @return A data frame in long format with one row per route and allocation
#'   plan. It contains Day.Type, hour, Route, plan, trips, and
#'   demand_per_day. The plan column identifies current, equal,
#'   proportional, or greedy
allocate_group <- function(this) {
  routes <- unique(this$Route)
  fleet_size <- sum(this$current)
  
  even <- equal_split(fleet_size, routes)
  weight <- sapply(routes, function(r) sum(this$demand_per_day[this$Route == r]))
  demand <- demand_split(fleet_size, routes, weight, fallback = even)
  greedy <- greedy_split(fleet_size, routes, weight, fallback = even)   # new
  
  current <- setNames(this$current, this$Route)[routes]
  placements <- list(current = current, equal = even, proportional = demand, greedy = greedy)
  
  map_dfr(names(placements), function(p) {
    data.frame(Day.Type = this$Day.Type[1],
               hour = this$hour[1],
               Route = routes,
               plan = p,
               trips = as.numeric(placements[[p]]),
               demand_per_day = this$demand_per_day[match(routes, this$Route)])
  })
}

# groups <- distinct(info, Day.Type, hour)
# allocation <- data.frame()

# for (group in seq_len(nrow(groups))) {
#   # routes running in this day type and hour
#   this <- info %>% 
#     filter(Day.Type == groups$Day.Type[group], hour == groups$hour[group])
#   
#   # print(this)
#   
#   routes <- unique(this$Route)
#   num_route <- length(routes)
#   fleet_size <- sum(this$current)
#   
#   # equal allocation of buses 
#   even <- rep(fleet_size %/% num_route, num_route) +
#     as.numeric(1:num_route <= fleet_size %% num_route)
#   names(even) <- routes
#   
#   # expected boardings per day for each route
#   weight <- sapply(routes, function(r) sum(this$demand_per_day[this$Route == r]))
#   
#   # demand-based split with a floor of 1
#   if (sum(weight) == 0) {
#     demand <- even
#   } else {
#     extra <- fleet_size - num_route # how much we can distribute (give everyone 1)
#     ideal <- extra * weight / sum(weight)
#     demand <- floor(ideal)
#     left <- extra - sum(demand)
#     if (left > 0) {
#       top <- order(ideal - demand, decreasing = TRUE)[1:left]
#       demand[top] <- demand[top] + 1
#     }
#     demand <- demand + 1 # add 1 to all demands
#   }
#   
#   current <- this$current
#   names(current) <- this$Route
#   
#   placements <- list(current = current[routes], equal = even, proportional = demand)
#   
#   # store one row per route and plan
#   for (placement in names(placements)) {
#     allocation <- rbind(allocation, data.frame(
#       Day.Type = groups$Day.Type[group],
#       hour = groups$hour[group], 
#       Route = routes,
#       plan = placement,
#       trips = as.numeric(placements[[placement]]),
#       demand_per_day = this$demand_per_day[match(routes, this$Route)]))
#   }
# }

# # allocation
# 
# # one row per route-hour, one column per plan
# info <- allocation %>%
#   pivot_wider(names_from = plan, values_from = trips)
# 
# # info
# 
# # check to see if allocations all have the same number of buses 
check <- function(info) {
  totals <- info %>%
  group_by(Day.Type, hour) %>%
  summarise(current_total = sum(current),
            equal_total = sum(equal),
            proportional_total = sum(proportional),
            greedy_total = sum(greedy),
            .groups = "drop")
  list(equal_ok = all(totals$equal_total == totals$current_total),
       proportional_ok = all(totals$proportional_total == totals$current_total),
       greedy_ok = all(totals$greedy_total == totals$current_total),
       min_buses = min(info$equal, info$proportional))
}
