# Final Project

## RIPTA Bus Trip Allocation

Public transit agencies have a limited number of bus trips to divide among their routes. Where those trips go affects how long riders wait and how crowded buses are.

One thing to consider is how to balance  demand and coverage. Sending more trips to busy routes serves more riders, but can leave riders on quieter routes with less frequent service.

One simple approach is to divide trips equally among routes. Another is to divide them in proportion to boardings.

This repository compares these approaches for Rhode Island Public Transit Authority (RIPTA) routes, currently using simulated ridership and on-time performance data. For each day type and hour, we keep the total number of trips the same and divide them using three plans:

- `current`: average scheduled trips per day, rounded to a whole number.
- `equal`: trips split as evenly as possible across routes.
- `proportional`: one trip per route, then the rest split by share of boardings.
- `greedy`: one trip per route, then repeatedly assigns to route with the largest current marginal score

We then simulate rider arrivals on 100 weekdays and weekends, and compare wait times, riders boarding each bus, and missed riders across the plans.

## Repository Structure

- clean_data.R: cleans the raw data and joins it into one row per scheduled trip
- allocation.R: functions that help allocate trips based on different plans
- simulation.R: functions that help simulate and score bus and passenger arrivals
- analysis.R: trip allocation, simulation and comparison of plans
- visualization.R: 
- test.R: 
- 
- README.md

## Functions

`clean_data.R`

- This script has no functions. It produces `trips` (one row per dated trip) and `route_period` (boardings per trip by route and day type).

`allocation.R`

- `route_info()` calculates average trips and boardings per day for each route, day type, and hour
- `allocate_group()` finds the amount of trips given to every route/hour group across all four plans for that group
- `allocate_buses()` creates a table with one row per route/hour and one column per plan
- `equal_split()` splits a fixed number of trips as evenly as possible across all routes
- `demand_split()` splits an a fixed number of trips across all routes in proportion with their demand, with a floor of 1
- `greedy_split()` splits a fixed number of trips across all routes that minimize total expected waiting

`simulation.R`

- `make_schedule()` spaces each route's trips evenly within the hour for one plan
- `draw_passengers()` simulates one day of passenger arrivals, for every hour/route grouping
- `score_plan()` assigns riders to the next bus on their route and calculates wait, boarding and missed-rider measures
- `simulate_waits()` runs `score_plan()` for each plan over many simulated days, using the same riders for every plan
- `summarise_sims()` takes in the simulation results and finds the average of each measure by plan
- `compare_plans()` takes in the simulation results and conducts paired t-test on the difference in mean wait times

## Set up your environment

Run this code to install necessary packages:

```r
install.packages(c("tidyverse", "lubridate", "testthat"))
```

Update the file paths in `clean_data.R` to where your data files are:

```r
rid_raw <- read_csv("ridership_simulated.csv", col_types = cols(.default = col_character()), na = c("", "NA"))
otp_raw <- read_csv("otp_simulated.csv", col_types = cols(.default = col_character()), na = c("", "NA"))
```

To run the analysis, open the project in RStudio and run

```r
source("analysis.R", print.eval = TRUE)
```

To run the tests, open the project in R and run

```r
source("tests/test_bikes.R")
```
