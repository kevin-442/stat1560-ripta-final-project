library(tidyverse)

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

# make_schedule(info, "Weekday", "equal", sort(unique(info$Route)))

# ' Simulate one day of passengers
#' 
#' 
#' stuff

draw_passengers <- function(h, routes) { # h is filtered to 1 day type
  # generates number of passengers for every row based off the demand per day
  n <- rpois(nrow(h), h$demand_per_day) 
  idx <- rep(seq_len(nrow(h)), n)
  
  tibble(rid = match(h$Route[idx], routes),
         # each passenger in an hour is randomly distributed (uniform) across the hour
         t = h$hour[idx] + runif(length(idx))) %>%
    
    mutate(key = rid * 1000 + t) # orders the arrival of passengers 
}

#' score one plan's schedule against one day of passengers
#' 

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
#' @return ... 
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

# average each metric by plan
summarise_sims <- function(sims) {
  sims %>%
    group_by(plan) %>%
    summarise(across(c(mean_wait, p90_wait, max_load, sd_load, missed), mean),
              .groups = "drop")
}

# paired t-test of mean wait between two plans
compare_plans <- function(sims, plan_a, plan_b) {
  paired <- sims %>%
    select(day, plan, mean_wait) %>%
    pivot_wider(names_from = plan, values_from = mean_wait) %>%
    mutate(diff = .data[[plan_a]] - .data[[plan_b]])
  t.test(paired$diff)
}

## check later ## 

# trips_per_hour <- trips %>%
#   count(Day.Type, hour) %>%
#   left_join(distinct(trips, Date, Day.Type) %>% count(Day.Type, name = "n_days"),
#             by = "Day.Type") %>%
#   mutate(trips_per_day = n / n_days)

# set.seed(1560)
# sims <- simulate_waits(info, day_type = "Weekday", n_days = 100)
# 
# 
# sims %>%
#   group_by(plan) %>%
#   summarise(mean_wait = mean(mean_wait), p90_wait = mean(p90_wait),
#             max_load = mean(max_load), sd_load = mean(sd_load), 
#             missed = mean(missed))
# 
# # paired comparison on the same days, difference between current and proportional
# paired <- sims %>%
#   select(day, plan, mean_wait) %>%
#   pivot_wider(names_from = plan, values_from = mean_wait) %>%
#   mutate(diff = current - proportional)
# t.test(paired$diff)
# 
# # paired comparison on the same days, difference between equal and proportional allocation
# paired <- sims %>%
#   select(day, plan, mean_wait) %>%
#   pivot_wider(names_from = plan, values_from = mean_wait) %>%
#   mutate(diff = equal - proportional)
# t.test(paired$diff)