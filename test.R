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
    mutate(start = hour,
           trips_per_day = num_trips / n_days,
           demand_per_day = boardings / n_days,
           avg_per_trip = demand_per_day / trips_per_day)
}

route_info(trips)
