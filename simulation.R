library(tidyverse)

#' Construct a simulated bus schedule for one allocation plan
#'
#' @description Uses the trip allocations for a selected day type to create one 
#'    row per scheduled bus and assigns evenly spaced departure times within 
#'    each hour
#'
#' @param info An allocation data frame containing Day.Type, Route, hour, and a 
#'    column for each allocation plan. 
#' @param day_type A character string identifying the day type to retain, such
#'    as "Weekday" or "Weekend"
#' @param plan A character string naming the allocation column to use, such
#'   as "current", "equal", "proportional", or "greedy"
#' @param routes A vector of route identifiers defining the route-to-integer
#'   mapping used to create our column rid. The same ordering must be used 
#'   when generating passengers
#'   
#' @return A dataframe with one row per simulated bus. It retains the allocation
#'   columns and adds n (the allocation count), k (the bus's position
#'   within its route/hour group), time (simulated time within the day),
#'   rid (route identifier), and key (combined route/time key).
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


#' Generate a simulated set of passenger arrival times for one day
#'
#' @description Simulates passenger counts for each route/hour using a Poisson 
#'    model and assigns each simulated passenger an arrival time uniformly 
#'    within that hour
#'
#' @param h A data frame for one day type, with one row per route/hour and
#'   columns Route, hour, and demand_per_day
#' @param routes A vector of route identifiers defining the route-to-integer
#'   mapping used to create our column rid. The same ordering must be used 
#'   when generating bus schedules 
#'
#' @return A dataframe with one row per simulated passenger and columns rid
#'   (route identifier), t (arrival time within the day), and key (combined 
#'   route/time key)
draw_passengers <- function(h, routes) {
  
  # generates number of passengers for every row based off the demand per day
  n <- rpois(nrow(h), h$demand_per_day) 
  idx <- rep(seq_len(nrow(h)), n)
  
  tibble(rid = match(h$Route[idx], routes),
         
         # each passenger in an hour is randomly distributed (uniform) across the hour
         t = h$hour[idx] + runif(length(idx))) %>%
    
    mutate(key = rid * 1000 + t) # orders the arrival of passengers 
}

#' Score a bus schedule against one simulated passenger sample
#'
#' @description Matches each passenger to the next bus in the combined 
#'    route/time ordering and calculates the waiting time and passenger load 
#'    summaries
#'
#' @param passengers A data frame returned by the function draw_passengers, 
#'    containing rid and key columns for each passenger
#' @param bus_sched A data frame returned by the function make_schedule, 
#'    containing rid and key columns for each scheduled bus
#'
#' @return A one-row data frame containing the summary information
#'    num_pass (total passengers),
#'    missed (number not served by a subsequent bus in the schedule),
#'    mean_wait (mean waiting time in minutes among served passengers), 
#'    p90_wait (90th percentile of waiting time among served passengers),
#'    max_load (largest number of passengers assigned to one bus), and
#'    sd_load (standard deviation of passenger loads across buses).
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

#' Simulate passenger waiting times under several allocation plans
#' 
#' @description Repeatedly simulates passenger arrivals for a selected day type 
#'    and evaluates the same passenger sample under each requested bus 
#'    allocation plan
#'
#' @param info A dataframe containing the demand per day and number of buses 
#'    allocated by different plans for every Route/hour group
#' @param day_type The day type we want to simulate, Weekday (default) or Weekend
#' @param n_days The number of days we want to simulate, represented by a 
#'    positive integer (default 100 days)
#' @param plan_names A list of the name of the allocation plans we want to 
#'    simulate. By default, the plans names are c("current", "equal", 
#'    "proporional", "greedy")
#' 
#' @return A data frame with one row per simulated day and plan. It contains
#'   day (replication number), plan (allocation plan name), and the
#'   performance measures returned by score_plan: num_pass, missed, mean_wait, 
#'   p90_wait, max_load, and sd_load
simulate_waits <- function(info, day_type = "Weekday", n_days = 100,
                           plan_names = c("current", "equal", "proportional", "greedy")) {
  routes <- sort(unique(info$Route))
  h <- filter(info, Day.Type == day_type)
  schedules <- lapply(setNames(plan_names, plan_names),
                      function(p) make_schedule(info, day_type, p, routes))
  
  results <- data.frame()
  for (day in seq_len(n_days)) {
    passengers <- draw_passengers(h, routes)
    
    for (p in plan_names) {
      results <- rbind(results,
                       data.frame(day = day,
                                  plan = p,
                                  score_plan(passengers, schedules[[p]])))
    }
  }
  results
}

#' Summarize simulation results by allocation plan
#'
#' @description Calculates the average of each simulation performance measure 
#'    across replications for each allocation plan
#'
#' @param sims A data frame returned by simulate_waits(), containing plan, 
#'    mean_wait, p90_wait, max_load, sd_load, and missed
#'
#' @return A dataframe with one row per allocation plan and columns plan,
#'   mean_wait, p90_wait, max_load, sd_load, and missed
summarise_sims <- function(sims) {
  sims %>%
    group_by(plan) %>%
    summarise(across(c(mean_wait, p90_wait, max_load, sd_load, missed), mean),
              .groups = "drop")
}

#' Compares mean waiting times between two allocation plans
#'
#' @description
#' Performs a paired t-test on the per-replication mean waiting times for
#' two allocation plans.
#'
#' @param sims A data frame returned by simulate_waits(), containing day, 
#'    plan, and mean_wait columns
#' @param plan_a The name of the first allocation plan
#' @param plan_b The name of the second allocation plan
#'
#' @return A test returned by t.test(), including the estimated mean paired 
#'    difference, confidence interval, test statistic, degrees of freedom, 
#'    and p-value
compare_plans <- function(sims, plan_a, plan_b) {
  paired <- sims %>%
    select(day, plan, mean_wait) %>%
    pivot_wider(names_from = plan, values_from = mean_wait) %>%
    mutate(diff = .data[[plan_a]] - .data[[plan_b]])
  t.test(paired$diff)
}