# RIPTA Bus Trip Allocation

## Purpose

Transit agencies have a limited number of bus trips to divide among their routes. Where those trips go affects how long riders wait and how crowded buses get. Sending more trips to busy routes serves more riders, but can leave quieter routes with infrequent service.

This project compares ways of making that trade-off for Rhode Island Public Transit Authority (RIPTA) routes, currently using **simulated** ridership and on-time performance data. For each day type and hour, every plan uses the same total number of trips and only changes which routes get them.

| Plan | How trips are divided |
|----|----|
| `current` | Average scheduled trips per day, rounded to a whole number |
| `equal` | As evenly as possible across routes |
| `proportional` | One trip per route, then the rest by share of boardings |
| `greedy` | One trip per route, then one at a time to the route where it most reduces estimated waiting |

We then simulate rider arrivals over 100 days, separately for weekdays and weekends, and compare waiting times, boardings per bus and missed riders.

## File structure

```         
.
├── clean_data.R # cleans the raw data into one row per dated trip
├── allocation.R # builds the four allocation plans
├── simulation.R # simulates riders and scores each plan
├── visualization.R # plots comparing the plans
├── analysis.R # runs the whole pipeline
├── test/ # testthat unit tests
├── figures/ # saved plots
└── README.md
```

### Main functions

| File | Function | What it does |
|----|----|----|
| `clean_data.R` | `clean_data()` | Reads the two raw CSV files and returns the cleaned trips |
| `allocation.R` | `route_info()` | Average trips and boardings per day by route, day type and hour |
|  | `equal_split()`, `demand_split()`, `greedy_split()` | Divide a fleet among routes |
|  | `allocate_group()` | All four plans for one day type and hour |
|  | `allocate_buses()` | All four plans for every route and hour |
|  | `check()` | Confirms the plans use the same number of trips |
| `simulation.R` | `make_schedule()` | Spaces each route's trips evenly within the hour |
|  | `draw_passengers()` | Simulates one day of rider arrivals |
|  | `score_plan()` | Puts riders on the next bus and measures waits and loads |
|  | `simulate_waits()` | Scores every plan over many days, using the same riders |
|  | `summarise_sims()` | Averages each measure by plan |
|  | `compare_plans()` | Paired t-test on daily mean wait |
| `visualization.R` | `plot_metrics()` | Boxplots of each measure by plan |
|  | `plot_tradeoff()` | Waiting time against crowding |
|  | `plot_paired_diff()` | Daily difference in mean wait between two plans |
|  | `plot_allocation()` | Trips per hour by plan for selected routes |

## Setup

Install the required packages:

``` r
install.packages(c("tidyverse", "lubridate", "testthat"))
```

Place the two data files in a `data/` folder in the project root:

```         
data/ridership_simulated.csv
data/otp_simulated.csv
```

## Demo

Run these from the project root:

``` r
source("clean_data.R")
source("allocation.R")
source("simulation.R")
source("visualization.R")
 
trips <- clean_data("data/ridership_simulated.csv",
                    "data/otp_simulated.csv")
info <- allocate_buses(trips) # one column of trips per plan
 
set.seed(1560)
sims <- simulate_waits(info, day_type = "Weekday", n_days = 10)
 
summarise_sims(sims)# average results by plan
compare_plans(sims, "greedy", "proportional") # paired t-test
plot_tradeoff(sims)
```

To run the full analysis for weekdays and weekends:

``` r
source("analysis.R", print.eval = TRUE)
```

## Running the checks

### Unit tests

From the project root:

``` r
testthat::test_dir("test")
```

The tests use small made-up inputs. They verify that:

- **Summaries:** trips, boardings and daily averages are correct for weekdays and weekends.
- **Allocation:** each split gives the expected trip counts, including with zero demand, one route or no spare buses. The four plans use the same total.
- **Greedy:** matches a hand calculation and a brute-force search for the smallest sum of demand / trips.
- **Schedules and riders:** buses are evenly spaced, and riders arrive on the right route in the right hour.
- **Scoring:** waiting times, missed riders and bus loads match worked examples.
- **Simulation:** there is one result per day and plan.

`clean_data()`, `summarise_sims()`, `compare_plans()` and the plotting functions don't have tests yet.

### Allocation check on the real pipeline

``` r
check(info)
```

`equal_ok`, `proportional_ok` and `greedy_ok` should be `TRUE`, meaning each plan uses the same number of trips as `current` in every hour. `min_buses` is the smallest number of trips the equal or proportional plan gives any route, and should be at least 1.

## Limitations

- The data are simulated, so results don't describe actual RIPTA service.
- Riders arrive at random within each hour, and buses are evenly spaced.
- Bus capacity and riders getting off aren't modeled. "Maximum load" means boardings on the busiest bus.
- The greedy plan minimizes a simplified estimate of waiting, one hour at a time.

## How we developed the design
We started with a question we both found interesting. If a transit agency has a fixed number of bus trips, how should it divide them among routes? We talked through what a good allocation should do, and settled on comparing waiting time, crowding and missed riders.

We chose the current schedule as our baseline and compared it with equal, proportional and greedy plans. To keep the comparison fair, every plan uses the same number of trips for each day type and hour, and is tested on the same simulated riders.

We organized the project as a pipeline. We started with cleaning the data, then allocating trips, simulating riders and visualizing the results. Keeping these steps in separate files made the code easier to divide, test and review. As the project developed, we revised our functions and added tests to check them against hand calculations and edge cases.

## Student Contributions

Kevin: worked on significant parts clean_data.R and visualization.R, added greedy tests to test.R, separated code into individual r scripts
Ian: worked on significant parts of simulation.R and test.R, cleaned up the allocation, and simulation codes

We worked together on planning, the slides, analysis.R and allocation.R. We split up the allocation functions
with Kevin working on greedy and Ian working on the proportional demand based allocations. We both troubleshooted a lot of Github errors together.
