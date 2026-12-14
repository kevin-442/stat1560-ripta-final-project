library(tidyverse)
library(testthat)

# load the project code, whether we run from the project root or a subfolder
for (f in c("clean_data.R", "allocation.R", "simulation.R")) {
  source(if (file.exists(f)) f else file.path("..", f))
}


# Demand summaries

test_that("route_info computes trips and boardings per day", {
  # Weekdays: January 2 has two trips (10 and 20 boardings)
  #           January 3 has one trip (30)
  # Weekend:  January 6 has one trip (7)
  trips <- tibble(
    Date = as.Date(c("2024-01-02", "2024-01-02", "2024-01-03", "2024-01-06")),
    Day.Type = c("Weekday", "Weekday", "Weekday", "Weekend"),
    Route = "A",
    hour = 8,
    Boardings = c(10L, 20L, 30L, 7L))
  
  out <- route_info(trips)
  weekday <- filter(out, Day.Type == "Weekday")
  weekend <- filter(out, Day.Type == "Weekend")
  
  expect_equal(weekday$num_trips, 3)
  expect_equal(weekday$boardings, 60)
  expect_equal(weekday$n_days, 2)
  expect_equal(weekday$trips_per_day, 1.5) # 3 trips / 2 days
  expect_equal(weekday$demand_per_day, 30) # 60 boardings / 2 days
  
  expect_equal(weekend$n_days, 1)
  expect_equal(weekend$trips_per_day, 1)   # 1 trip / 1 day
  expect_equal(weekend$demand_per_day, 7)  # 7 boardings / 1 day
})


# Allocation

test_that("equal_split divides trips evenly", {
  routes <- c("A", "B", "C")
  
  expect_equal(equal_split(3, routes), c(A = 1, B = 1, C = 1))
  expect_equal(equal_split(5, "A"), c(A = 5))
  # the extra bus goes to the first route
  expect_equal(equal_split(10, routes), c(A = 4, B = 3, C = 3))
})

test_that("demand_split splits by weight and keeps at least one bus", {
  routes <- c("A", "B", "C")
  
  # Each route gets 1 bus, leaving 7 to split by demand (60, 30, 10)
  # Ideal shares: 4.2, 2.1, 0.7 -> round down: 4, 2, 0
  # The leftover bus goes to the largest remainder (C) -> 4, 2, 1
  # Add the first bus back -> 5, 3, 2
  out <- demand_split(10, routes, c(A = 60, B = 30, C = 10),
                      fallback = equal_split(10, routes))
  expect_equal(as.numeric(out), c(5, 3, 2))
  
  fb <- equal_split(7, routes)
  
  # no demand anywhere: use the fallback
  expect_equal(demand_split(7, routes, c(A = 0, B = 0, C = 0), fb), fb)
  
  # zero-demand routes still get one bus
  out <- demand_split(7, routes, c(A = 10, B = 0, C = 0), fb)
  expect_equal(as.numeric(out), c(5, 1, 1))
  
  # one route
  out <- demand_split(4, "A", c(A = 9), equal_split(4, "A"))
  expect_equal(as.numeric(out), 4)
})

test_that("greedy_split matches a hand calculation", {
  # Start at 1, 1, 1, then hand out 7 buses using w / (n * (n + 1))
  # Order: A, B, A, A (tie), B (tie), C, A -> 5, 3, 2
  routes <- c("A", "B", "C")
  out <- greedy_split(10, routes, c(60, 30, 10), equal_split(10, routes))
  
  expect_equal(out, c(A = 5, B = 3, C = 2))
})

test_that("greedy_split differs from demand_split on skewed demand", {
  routes <- c("A", "B")
  fb <- equal_split(10, routes)
  
  greedy <- greedy_split(10, routes, c(90, 10), fb)
  prop <- demand_split(10, routes, c(90, 10), fb)
  
  expect_equal(as.numeric(greedy), c(7, 3))
  expect_equal(as.numeric(prop), c(8, 2))
})

test_that("greedy_split handles edge cases", {
  routes <- c("A", "B", "C")
  fb <- equal_split(7, routes)
  
  # no demand anywhere: use the fallback
  expect_equal(greedy_split(7, routes, c(0, 0, 0), fb), fb)
  
  # zero-demand routes still get one bus
  out <- greedy_split(7, routes, c(10, 0, 0), fb)
  expect_equal(as.numeric(out), c(5, 1, 1))
  
  # no extra buses to hand out
  out <- greedy_split(3, routes, c(10, 5, 1), fb)
  expect_equal(as.numeric(out), c(1, 1, 1))
})

test_that("greedy_split minimizes sum(weight / trips)", {
  routes <- c("A", "B", "C")
  w <- c(50, 20, 5)
  cost <- function(n) sum(w / n)
  
  # brute force every way to give 3 routes 10 buses, at least 1 each
  all_plans <- expand.grid(A = 1:8, B = 1:8, C = 1:8)
  all_plans <- all_plans[rowSums(all_plans) == 10, ]
  best <- min(apply(all_plans, 1, cost))
  
  out <- greedy_split(10, routes, w, equal_split(10, routes))
  
  expect_equal(sum(out), 10)
  expect_equal(cost(out), best)
})

test_that("allocate_group returns plans with the same total", {
  group <- data.frame(Day.Type = "Weekday", hour = 8, Route = c("A", "B", "C"),
                      current = c(4, 2, 1), demand_per_day = c(100, 20, 5))
  out <- allocate_group(group)
  
  expect_equal(nrow(out), 12) # 3 routes x 4 plans
  expect_setequal(out$plan, c("current", "equal", "proportional", "greedy"))
  expect_true(all(tapply(out$trips, out$plan, sum) == 7))
  
  trips_for <- function(p) {
    rows <- filter(out, plan == p)
    rows$trips[match(group$Route, rows$Route)]
  }
  
  # proportional: 1 each, then split 4 by demand -> 3.2, 0.64, 0.16
  # round down: 3, 0, 0, and the leftover goes to B -> 4, 2, 1
  expect_equal(trips_for("proportional"), c(4, 2, 1))
  
  # equal: 7 trips over 3 routes, the extra goes to the first route
  expect_equal(trips_for("equal"), c(3, 2, 2))
  
  # zero demand 
  group2 <- data.frame(Day.Type = "Weekday", hour = 8, Route = c("A", "B"),
                      current = c(2, 3), demand_per_day = c(50, 0))
  zero_test <- allocate_group(group2)
  
  trips_for2 <- function(p) {
    rows <- filter(zero_test, plan == p)
    rows$trips[match(group2$Route, rows$Route)]
  }
  expect_equal(trips_for2("proportional"), c(4, 1))
})


# Schedules, passengers, and scoring

test_that("make_schedule spaces trips evenly inside an hour", {
  info <- data.frame(Day.Type = "Weekday", hour = 8, Route = c("A", "B"),
                     current = c(1, 3), equal = c(2, 2), proportional = c(3, 1))
  schedule <- make_schedule(info, "Weekday", "proportional",
                            routes = c("A", "B"))
  
  expect_equal(nrow(schedule), 4)
  
  # route A, 3 trips: 8:10, 8:30, 8:50
  expect_equal(schedule$time[schedule$Route == "A"], 8 + c(0.5, 1.5, 2.5) / 3)
  
  # route B, 1 trip: 8:30
  expect_equal(schedule$time[schedule$Route == "B"], 8.5)
  
  # route numbers follow the routes argument and keys are sorted
  expect_equal(schedule$rid[schedule$Route == "B"], 2)
  expect_false(is.unsorted(schedule$key))
})

test_that("draw_passengers puts riders in the right route and hour", {
  set.seed(1560)
  h <- data.frame(Route = c("A", "B"), hour = c(8, 9),
                  demand_per_day = c(50, 10))
  p <- draw_passengers(h, routes = c("A", "B"))
  
  expect_named(p, c("rid", "t", "key"))
  expect_true(all(p$rid %in% 1:2))
  expect_true(all(p$t[p$rid == 1] >= 8 & p$t[p$rid == 1] < 9))
  expect_true(all(p$t[p$rid == 2] >= 9 & p$t[p$rid == 2] < 10))
  expect_equal(p$key, p$rid * 1000 + p$t)
  
  # zero demand gives zero passengers
  h <- data.frame(Route = "A", hour = 8, demand_per_day = 0)
  expect_equal(nrow(draw_passengers(h, "A")), 0)
})

test_that("score_plan computes waits and missed riders", {
  # route A (rid 1) buses at 8:30 and 9:30, route B (rid 2) bus at 8:30
  schedule <- data.frame(rid = c(1, 1, 2), key = c(1008.5, 1009.5, 2008.5))
  
  # five riders:
  #  1. A at 8:00 -> 8:30 bus, waits 30 min
  #  2. A at 9:00 -> 9:30 bus, waits 30 min
  #  3. A at 9:45 -> no more A buses, missed
  #  4. B at 8:15 -> 8:30 bus, waits 15 min
  #  5. B at 8:45 -> B's only bus already left, missed
  passengers <- data.frame(
    rid = c(1, 1, 1, 2, 2),
    key = c(1008.0, 1009.0, 1009.75, 2008.25, 2008.75))
  scores <- score_plan(passengers, schedule)
  
  expect_equal(scores$num_pass, 5)
  expect_equal(scores$missed, 2)
  expect_equal(scores$mean_wait, 25) # (30 + 30 + 15) / 3
  expect_equal(scores$max_load, 1)
  expect_equal(scores$sd_load, 0)
})

test_that("score_plan counts riders sharing a bus", {
  schedule <- data.frame(rid = c(1, 1), key = c(1008.5, 1009.5))
  passengers <- data.frame(rid = c(1, 1, 1), key = c(1008.0, 1008.25, 1009.0))
  scores <- score_plan(passengers, schedule)
  
  expect_equal(scores$missed, 0)
  expect_equal(scores$max_load, 2)
  expect_equal(scores$mean_wait, (30 + 15 + 30) / 3)
  expect_equal(scores$sd_load, sd(c(2, 1)))
})

test_that("score_plan gives sensible results for random riders", {
  set.seed(1560)
  schedule <- data.frame(
    rid = rep(1:3, each = 4),
    key = rep(1:3, each = 4) * 1000 + rep(c(8.1, 8.4, 8.6, 8.9), 3))
  passengers <- data.frame(rid = sample(1:3, 500, replace = TRUE),
                           t = runif(500, 8, 9)) %>%
    mutate(key = rid * 1000 + t)
  scores <- score_plan(passengers, schedule)
  
  expect_gte(scores$mean_wait, 0)
  expect_lte(scores$p90_wait, 18) # longest gap between buses is 18 min
  expect_gt(scores$missed, 0)     # riders after 8:54 have no bus left
  expect_lt(scores$missed, 500)
})


# Simulation

# 2 day types x 2 routes x 3 hours
# greedy trips worked out by hand: weekday 3/1, weekend 2/2
sim_info <- data.frame(
  Day.Type = rep(c("Weekday", "Weekend"), each = 6),
  Route = rep(rep(c("A", "B"), each = 3), 2),
  hour = rep(8:10, 4),
  demand_per_day = c(rep(50, 3), rep(10, 3), rep(1000, 6)),
  current = rep(rep(c(3, 1), each = 3), 2),
  equal = rep(2, 12),
  proportional = rep(rep(c(3, 1), each = 3), 2),
  greedy = c(rep(3, 3), rep(1, 3), rep(2, 6)))

test_that("simulate_waits returns one row per day and plan", {
  set.seed(1560)
  sims <- simulate_waits(sim_info, "Weekday", n_days = 20)
  
  expect_equal(nrow(sims), 20 * 4)
  expect_setequal(sims$plan, c("current", "equal", "proportional", "greedy"))
  expect_equal(sort(unique(sims$day)), 1:20)
  expect_true(all(c("mean_wait", "p90_wait", "max_load", "sd_load", "missed")
                  %in% names(sims)))
})

test_that("greedy behaves correctly in the simulation", {
  set.seed(1560)
  sims <- simulate_waits(sim_info, "Weekday", n_days = 200)
  greedy <- filter(sims, plan == "greedy")
  current <- filter(sims, plan == "current")
  equal <- filter(sims, plan == "equal")
  
  # same trips and same riders, so results should match exactly
  expect_equal(greedy$mean_wait, current$mean_wait)
  expect_equal(greedy$missed, current$missed)
  
  # route A is much busier, so greedy should beat an equal split on average
  expect_lt(mean(greedy$mean_wait), mean(equal$mean_wait))
})