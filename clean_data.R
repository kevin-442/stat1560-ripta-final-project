library(tidyverse)

#' Read a CSV
#' 
#' @description Reads only the request column and keep every one
#' as character, so nothing is mis-typed. Blank cells and NA become
#' missing values.
#' 
#' @param path Path to the CSV file
#' @param cols_needed Character vector of the column names to read
#'
#' @return A tibble of character columns, one for each name in `cols_needed` 
read_text_csv <- function(path, cols_needed) {
  read_csv(path, col_select = all_of(cols_needed),
           col_types = cols(.default = col_character()))
}

#' Clean the ridership file
#'
#' @description Standardizes Route and Trip, drops rows missing a key, 
#' drops duplicate Ride.IDs and rows where Ride.Count is not 1, 
#' then sums boardings up to the trip level.
#'
#' @param path Path to the ridership CSV
#'
#' @return A dataframe with one row per dated trip (Date, Route, Trip) 
#' and its total number of Boardings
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
#' 
#' @description Standardizes Route and Trip, drops rows missing a key, and
#'    collapses the timepoint rows to one row per dated trip. 
#'
#' @param path Path to the on-time-performance (OTP) CSV
#'
#' @return A dataframe with one row per dated trip including date, route, trip, 
#' the hour the trip starts, and Day.Type ("Weekday" or "Weekend")
clean_otp <- function(path) {
  read_text_csv(path, c("Date", "Route", "Trip", "Stop.Sequence",
                        "Scheduled.Time")) %>%
  mutate(
    Date = ymd(Date),
    Route = str_to_upper(str_squish(Route)),
    Trip = str_squish(Trip),
    Stop.Sequence = as.integer(Stop.Sequence),
    Scheduled.Time = ymd_hms(Scheduled.Time, quiet = TRUE)) %>%  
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
#' @description Joins the cleaned ridership counts onto the scheduled trips.
#'    Every scheduled trip is kept, such that trips with no ridership records 
#'    get 0 boardings.
#'
#' @param rid_path Path to the ridership CSV
#' @param otp_path Path to the on-time-performance (OTP) CSV
#'
#' @return A dataframe with one row per scheduled trip: Date, Route, Trip,
#'    hour, Day.Type, and Boardings
clean_data <- function(rid_path, otp_path) {
  clean_otp(otp_path) %>%
    left_join(clean_ridership(rid_path), by = c("Date", "Route", "Trip")) %>%
    mutate(Boardings = replace_na(Boardings, 0L))
}