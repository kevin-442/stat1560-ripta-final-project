library(tidyverse)
library(lubridate)
library(testthat)

if (file.exists("clean_data.R")) {
  source("clean_data.R")
} else {
  source("../clean_data.R")
}
if (file.exists("allocation.R")) {
  source("allocation.R")
} else {
  source("../allocation.R")
}
if (file.exists("simulation.R")) {
  source("simulation.R")
} else {
  source("../simulation.R")
}

test_that("route_info computes trips and boardings per day", {
  
  # Weekdays: January 2 has two trips (10 and 20 boardings) 
  #           January 3 has one trip (30)
  # Weekend: January 6 has one trip (8 boardings)
  trips <- tibble(
    Date = as.Date(c("2024-01-02", "2024-01-02", "2024-01-03", "2024-01-06")),
    Day.Type = c("Weekday", "Weekday", "Weekday", "Weekend"),
    Route = "A", hour = 8,
    Boardings = c(10L, 20L, 30L, 7L))
  
  out <- route_info(trips)
  weekday <- filter(out, Day.Type == "Weekday")
  weekend <- filter(out, Day.Type == "Weekend")
  
  # === tests for the weekdays === #
  expect_equal(weekday$num_trips, 3)
  expect_equal(weekday$boardings, 60)
  
  # two different weekdays in the data
  expect_equal(weekday$n_days, 2) 
  
  expect_equal(weekday$trips_per_day, 1.5) # 3 trips / 2 days
  expect_equal(weekday$demand_per_day, 30) # 60 boardings / 2 days
  
  # === tests for the weekends === #
  expect_equal(weekend$n_days, 1)
  expect_equal(weekend$trips_per_day, 1) # 1 trip / 1 day
  expect_equal(weekend$demand_per_day, 7) # 8 boardings / 1 day
})

test_that("equal_split divides trips evenly", {
  test1 <- equal_split(3, c("A", "B", "C"))
  expect_equal(sum(test1), 3)
  expect_equal(as.numeric(test1), c(1, 1, 1)) # divides evenly between 3 routes
  
  test2 <- equal_split(5, "A")
  expect_equal(sum(test2), 5)
  expect_equal(as.numeric(test2), 5) # only one route
  
  test3 <- equal_split(10, c("A", "B", "C"))
  expect_equal(sum(test3), 10)
  expect_equal(sort(as.numeric(test3), decreasing = TRUE), c(4, 3, 3)) # Extra buses get added to first routes
  expect_equal(names(test3), c("A", "B", "C"))
})

test_that("demand_split works properly (floor, weight-based splitting, e.t.c)", {
  # fleet of size 10, 3 routes, demands 60, 30, 10
  # Everybody gets at least 1, so we distribute 10 - 3 = 7 buses
  
  # The weights are 60/100, 30/100, 10/100 --- multiply all by 7
  # Distributed to 420/100, 210/100, 70/100 -> 4.2, 2.1, 0.7
  
  # Round down: 4, 2, 0 (6 buses used). The leftover trip goes to the largest remainder 
  # The largest remainder is (0.7, route C), so they get another bus
  # Add the floor of 1 back -> 5, 3, 2
  test1 <- demand_split(10, c("A", "B", "C"),
                        weight = c(A = 60, B = 30, C = 10),
                        fallback = equal_split(10, c("A", "B", "C")))
  expect_equal(as.numeric(test1), c(5, 3, 2))
  
  ### zero demand and one route ###
  routes <- c("A", "B", "C")
  fb <- equal_split(7, routes)
  
  # no demand anywhere, falls back to the equal split
  expect_equal(demand_split(7, routes, c(A = 0, B = 0, C = 0), fb), fb)
  
  # a route with zero demand still gets its floor of 1
  out <- demand_split(7, routes, c(A = 10, B = 0, C = 0), fb)
  expect_equal(as.numeric(out), c(5, 1, 1))
  
  # one route
  expect_equal(as.numeric(demand_split(4, "A", c(A = 9), equal_split(4, "A"))), 4)
})

test_that("allocate_group returns plans with the same total", {
  this <- data.frame(Day.Type = "Weekday", hour = 8, Route = c("A", "B", "C"),
                 current = c(4, 2, 1), demand_per_day = c(100, 20, 5))
  test <- allocate_group(this)
  
  expect_equal(nrow(test), 12) # 3 routes x 4 plans = 12
  expect_setequal(test$plan, c("current", "equal", "proportional", "greedy"))
  totals <- tapply(test$trips, test$plan, sum)
  expect_true(all(totals == 7))
  
  # hand calculation for the proportional plan: 
  # give each route 1, split the remaining 4 by demand 
  # 100:20:5 -> 100/125, 20/125, 5/125 -> multiply by 4 -> 3.2, 0.64, 0.16
  # Round down: 3, 0, 0, and the leftover trip goes to B 
  # Add the floor back: 4, 2, 1
  
  prop <- filter(test, plan == "proportional")
  expect_equal(prop$trips[match(c("A", "B", "C"), prop$Route)], c(4, 2, 1))
  
  # equal: 7 trips over 3 routes -> 3, 2, 2 (the extra trip goes to the first route)
  equal <- filter(test, plan == "equal")
  expect_equal(sort(equal$trips), c(2, 2, 3))
})

test_that("make_schedule spaces trips evenly inside an hour", {
  info <- data.frame(Day.Type = "Weekday", hour = 8, Route = c("A", "B"),
                     current = c(1, 3), equal = c(2, 2), proportional = c(3, 1))
  schedule <- make_schedule(info, "Weekday", "proportional", routes = c("A", "B"))
  
  expect_equal(nrow(schedule), 4) # 4 total buses
  
  # route A, 3 trips: 8 + (k - 0.5)/3 = 8:10, 8:30, 8:50
  expect_equal(schedule$time[schedule$Route == "A"], 8 + c(0.5, 1.5, 2.5) / 3)
  
  # route B, 1 trip: middle of the hour, 8:30
  expect_equal(schedule$time[schedule$Route == "B"], 8.5)
  
  # route numbers follow the routes argument and keys are sorted
  expect_equal((schedule$rid[schedule$Route == "B"]), 2)
  expect_true(!is.unsorted(schedule$key))
})

test_that("draw_passengers puts riders in the right route and hour", {
  h <- data.frame(Route = c("A", "B"), hour = c(8, 9), demand_per_day = c(50, 10))
  
  set.seed(1560)
  p <- draw_passengers(h, routes = c("A", "B"))
  
  # all rows are there
  expect_named(p, c("rid", "t", "key"))
  expect_true(all(p$rid %in% 1:2))
  
  # route A riders arrive during hour 8, route B riders during hour 9
  expect_true(all(p$t[p$rid == 1] >= 8 & p$t[p$rid == 1] < 9))
  expect_true(all(p$t[p$rid == 2] >= 9 & p$t[p$rid == 2] < 10))
  
  expect_equal(p$key, p$rid * 1000 + p$t)
  
  # 0 demand gets 0 passengers 
  h <- tibble(Route = "A", hour = 8, demand_per_day = 0)
  expect_equal(nrow(draw_passengers(h, "A")), 0)
})

test_that("score_plan works as intended", {
  # === Calculations by hand === #
  # route A (rid 1) buses at 8:30 and 9:30
  # route B (rid 2) bus at 8:30
  schedule <- data.frame(rid = c(1, 1, 2), key = c(1008.5, 1009.5, 2008.5))
  
  # five riders:
  #  1. A at 8:00 -> takes the 8:30 bus, waits 30 min
  #  2. A at 9:00 -> takes the 9:30 bus, waits 30 min
  #  3. A at 9:45 -> no more A buses (the next bus is route B's) -> missed
  #  4. B at 8:15 -> takes the 8:30 bus, waits 15 min
  #  5. B at 8:45 -> B's only bus already left -> missed
  passengers <- data.frame(rid = c(1, 1, 1, 2, 2),
                key = c(1008.0, 1009.0, 1009.75, 2008.25, 2008.75))
  scores <- score_plan(passengers, schedule)
  
  expect_equal(scores$num_pass, 5)
  expect_equal(scores$missed, 2)
  expect_equal(scores$mean_wait, 25) # (30 + 30 + 15) / 3
  expect_equal(scores$max_load, 1) # each bus carried one rider
  expect_equal(scores$sd_load, 0)
  
  # riders sharing buses 
  schedule2 <- data.frame(rid = c(1, 1), key = c(1008.5, 1009.5))
  passengers2 <- data.frame(rid = c(1, 1, 1), key = c(1008.0, 1008.25, 1009.0))
  scores2 <- score_plan(passengers2, schedule2)
  
  expect_equal(scores2$missed, 0)
  expect_equal(scores2$max_load, 2) # first bus carries two riders
  expect_equal(scores2$mean_wait, (30 + 15 + 30) / 3) # 8:00 -> 30, 8:15 -> 15, 9:00 -> 30
  expect_equal(scores2$sd_load, sd(c(2, 1)))
  
  # more tests 
  set.seed(1560)
  sched <- data.frame(rid = rep(1:3, each = 4), 
                      key = rep(1:3, each = 4) * 1000 + rep(c(8.1, 8.4, 8.6, 8.9), 3))
  pass <- data.frame(rid = sample(1:3, 500, replace = TRUE), t = runif(500, 8, 9)) %>%
    mutate(key = rid * 1000 + t)
  test3 <- score_plan(pass, sched)
  
  expect_gte(test3$mean_wait, 0)
  expect_lte(test3$p90_wait, 18) # the longest gap between buses is 0.3 h = 18 min
  expect_gt(test3$missed, 0) # riders arriving after 8:54 have no bus left on their route
  expect_lt(test3$missed, 500) # very rare, almost impossible for 500 to miss the buses
})

# info table with 12 total rows
sim_info <- data.frame(
  Day.Type = rep(c("Weekday", "Weekend"), each = 6),
  Route = rep(rep(c("A", "B"), each = 3), 2),
  hour = rep(8:10, 4),
  demand_per_day = c(rep(50, 3), rep(10, 3), rep(1000, 6)),
  current = c(3, 3, 3, 1, 1, 1, 3, 3, 3, 1, 1, 1),
  equal = c(2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2),
  proportional = c(3, 3, 3, 1, 1, 1, 3, 3, 3, 1, 1, 1))

test_that("simulate_waits returns one row per day and plan", {
  set.seed(1560)
  simulation <- simulate_waits(sim_info, "Weekday", n_days = 20, plan_names = c("current", "equal", "proportional"))
  
  # total rows should be number of days times the number of plans we have
  expect_equal(nrow(simulation), 20 * 3) 
  
  expect_setequal(simulation$plan, c("current", "equal", "proportional"))
  expect_equal(sort(unique(simulation$day)), 1:20)
  expect_true(all(c("mean_wait", "p90_wait", "max_load", "sd_load", "missed") %in% names(simulation)))
})

