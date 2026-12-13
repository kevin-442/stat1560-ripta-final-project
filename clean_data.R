library(tidyverse)
library(lubridate)

#' Read a CSV
read_text_csv <- function(path) {
  read_csv(path, col_types = cols(.default = col_character()),
           na = c("", "NA"), show_col_types = FALSE)
}

clean_ridership <- function(path, tz = "America/New_York") {
  rid_raw <- read_text_csv(path)

  rid_raw %>%
  select(Ride.ID, Date, Route, Trip, Direction, RunId, Time, Day.of.Week, Ride.Count) %>%
  mutate(
    Date = ymd(Date),
    Time = ymd_hms(Time, tz = tz, quiet = TRUE),
    Route = str_to_upper(str_squish(Route)),
    Trip = str_squish(Trip),
    Ride.Count = as.integer(Ride.Count)) %>%
  filter(!is.na(Date), !is.na(Route), !is.na(Trip), !is.na(Time)) %>%
  distinct(Ride.ID, .keep_all = TRUE) %>%
  filter(Ride.Count == 1)
}

# now the OTP file, same idea
otp_raw <- read_csv("../data/otp_simulated_january.csv", col_types = cols(.default = col_character()), na = c("", "NA"))
# cat("OTP raw rows:", nrow(otp_raw), "\n")

otp <- otp_raw %>%
  mutate(
    Date = ymd(Date),
    Route = str_to_upper(str_squish(Route)),
    Trip = str_squish(Trip),
    Stop.Sequence = as.integer(Stop.Sequence),
    Scheduled.Time = ymd_hms(Scheduled.Time, tz = tz, quiet = TRUE),
    Delay.Sec = as.numeric(Delay.Sec)
  )

otp %>% summarise(across(c(Date, Route, Trip, Stop.Sequence, Scheduled.Time), ~ sum(is.na(.x)))) %>% print()
# cat("Duplicate timepoint rows:", sum(duplicated(otp[, c("Date", "Route", "Trip", "Stop.Sequence")])), "\n")

# collapse many timepoint rows into one row per dated trip
# the trip's start time is the scheduled time at Stop.Sequence 1
otp_trips <- otp %>%
  filter(!is.na(Date), !is.na(Route), !is.na(Trip), !is.na(Stop.Sequence), !is.na(Scheduled.Time)) %>%
  distinct(Date, Route, Trip, Stop.Sequence, .keep_all = TRUE) %>%
  group_by(Date, Route, Trip) %>%
  arrange(Stop.Sequence, .by_group = TRUE) %>%
  summarise(
    Direction = first(Direction),
    RunId = first(RunId),
    Start.Time = first(Scheduled.Time),
    n_timepoints = n(),
    mean_delay_sec = mean(Delay.Sec, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  mutate (
    hour = hour(Start.Time),
    Day.Type = case_when(
      wday(Date) %in% c(1, 7) ~ "Weekend",
      TRUE ~ "Weekday"
  )
  )
cat("OTP unique dated trips:", nrow(otp_trips), "\n")

# sum boardings up to the trip level so it matches the OTP level before joining
rid_trips <- rid_clean %>%
  group_by(Date, Route, Trip) %>%
  summarise(Boardings = sum(Ride.Count, na.rm = TRUE), .groups = "drop")

# # every ridership trip should exist in OTP, this shows any that don't
# unmatched <- anti_join(rid_trips, otp_trips, by = c("Date", "Route", "Trip"))
# cat("Ridership trips with no OTP match:", nrow(unmatched), "\n")

# keep every scheduled trip; trips with no ridership rows get NA
trips <- otp_trips %>%
  left_join(rid_trips, by = c("Date", "Route", "Trip")) %>%
  mutate(has_ridership_record = !is.na(Boardings))

# demand (boardings) and supply (trips) by route, day type, and time period
route_period <- trips %>%
  group_by(Route, Day.Type) %>%
  summarise(
    Trips = n(),
    Trips.w.Data = sum(has_ridership_record),
    Boardings = sum(Boardings, na.rm = TRUE),
    Boardings.per.Trip = Boardings / pmax(Trips.w.Data, 1),
    .groups = "drop"
  )

# write_csv(trips, "trips_clean.csv")
# write_csv(route_period, "route_period_summary.csv")