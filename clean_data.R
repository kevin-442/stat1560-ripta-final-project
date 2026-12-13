library(tidyverse)
library(lubridate)

#' Read a CSV
read_text_csv <- function(path, cols_needed) {
  read_csv(path, col_select = all_of(cols_needed),
           col_types = cols(.default = col_character()),
           na = c("", "NA"), show_col_types = FALSE)
}

#' Clean the ridership file
#' 
#' @param path - This is the path to the ridership CSV
#' @return - 
clean_ridership <- function(path) {
  read_text_csv(path, c("Ride.ID", "Date", "Route", "Trip", "Ride.Count")) %>%
  mutate(
    Date = ymd(Date),
    Route = str_to_upper(str_squish(Route)),
    Trip = str_squish(Trip),
    Ride.Count = as.integer(Ride.Count)) %>%
  filter(!is.na(Date), !is.na(Route), !is.na(Trip)) %>%
  distinct(Ride.ID, .keep_all = TRUE) %>%
  filter(Ride.Count == 1) %>%
  group_by(Date, Route, Trip) %>%
  summarise(Boardings = sum(Ride.Count), .groups = "drop")
}

#' Clean the on-time-performance file and collapse it to
#' one row per dated trip
clean_otp <- function(path, tz = "America/New_York") {
  read_text_csv(path, c("Date", "Route", "Trip", "Stop.Sequence",
                        "Scheduled.Time")) %>%
  mutate(
    Date = ymd(Date),
    Route = str_to_upper(str_squish(Route)),
    Trip = str_squish(Trip),
    Stop.Sequence = as.integer(Stop.Sequence),
    Scheduled.Time = ymd_hms(Scheduled.Time, tz = tz, quiet = TRUE)) %>%  
    filter(!is.na(Date), !is.na(Route), !is.na(Trip), 
           !is.na(Stop.Sequence), !is.na(Scheduled.Time)) %>%
    group_by(Date, Route, Trip) %>%
    slice_min(Stop.Sequence, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    mutate (
    hour = hour(Scheduled.Time),
    Day.Type = case_when(wday(Date) %in% c(1, 7) ~ "Weekend",
                         TRUE ~ "Weekday")) %>%
    select(Date, Route, Trip, hour, Day.Type)
}

#' Build the clean trip level data set
#' 
#' 
clean_data <- function(rid_path, otp_path, tz = "America/New_York") {
  clean_otp(otp_path, tz) %>%
    left_join(clean_ridership(rid_path), by = c("Date", "Route", "Trip")) %>%
    mutate(Boardings = replace_na(Boardings, 0L))
}

# cat("OTP unique dated trips:", nrow(otp_trips), "\n")
# 
# # sum boardings up to the trip level so it matches the OTP level before joining
# rid_trips <- rid_clean %>%
#   group_by(Date, Route, Trip) %>%
#   summarise(Boardings = sum(Ride.Count, na.rm = TRUE), .groups = "drop")
# 
# # # every ridership trip should exist in OTP, this shows any that don't
# # unmatched <- anti_join(rid_trips, otp_trips, by = c("Date", "Route", "Trip"))
# # cat("Ridership trips with no OTP match:", nrow(unmatched), "\n")
# 
# # keep every scheduled trip; trips with no ridership rows get NA
# trips <- otp_trips %>%
#   left_join(rid_trips, by = c("Date", "Route", "Trip")) %>%
#   mutate(has_ridership_record = !is.na(Boardings))
# 
# # demand (boardings) and supply (trips) by route, day type, and time period
# route_period <- trips %>%
#   group_by(Route, Day.Type) %>%
#   summarise(
#     Trips = n(),
#     Trips.w.Data = sum(has_ridership_record),
#     Boardings = sum(Boardings, na.rm = TRUE),
#     Boardings.per.Trip = Boardings / pmax(Trips.w.Data, 1),
#     .groups = "drop"
#   )
# 
# # write_csv(trips, "trips_clean.csv")
# # write_csv(route_period, "route_period_summary.csv")