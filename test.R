source("clean_data.R")
source("allocation.R")
source("simulation.R")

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