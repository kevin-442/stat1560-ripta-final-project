# functions here load, clean, and combine the ridership and OTP data.

# read the ridership file and set types
read_ridership <- function(path, timezone = "America/New_York") {
  read_csv(path, col_types = cols(.default = col_character()),
           na = c("", "NA")) %>%
    select(Ride.ID, Date, Route, Trip, Time, Ride.Count) %>%
    mutate(
      Date = ymd(Date),
      Time = ymd_hms(Time, tz = timezone, quiet = TRUE),
      Route = str_to_upper(str_squish(Route)),
      Trip = str_squish(Trip),
      Ride.Count = as.integer(Ride.Count)
    )
}

# remove rows that cannot be assigned to a trip, repeated boardings
# and rows that are not single boarding
clean_ridership <- function(ridership) {
  ridership %>%
    filter(!is.na(Date), !is.na(Route), !is.na(Trip), !is.na(Time)) %>%
    distinct(Ride.ID, .keep_all = TRUE) %>%
    filter(Ride.Count == 1)
}

# read the otp file and set types
read_otp <- function(path, timezone = "America/New_York") {
  read_csv(path, col_types = cols(.default = col_character()),
           na = c("", "NA")) %>%
    select(Date, Route, Trip, Direction, Stop.Sequence, Scheduled.Time) %>%
    mutate(
      Date = ymd(Date),
      Route = str_to_upper(str_squish(Route)),
      Trip = str_squish(Trip),
      Stop.Sequence = as.integer(Stop.Sequence),
      Scheduled.Time = ymd_hms(Scheduled.Time, tz = timezone, quiet = TRUE)
    )
}

# remove incomplete rows and repeated time points.
clean_otp <- function(otp) {
  otp %>%
    filter(!is.na(Date), !is.na(Route), !is.na(Trip),
           !is.na(Stop.Sequence), !is.na(Scheduled.Time)) %>%
    distinct(Date, Route, Trip, Stop.Sequence, .keep_all = TRUE)
}

# collapse time points to one row per dated trip and label each trip
# with its day type and time period
build_scheduled_trips <- function(otp_clean) {
  otp_clean %>%
    group_by(Date, Route, Trip) %>%
    arrange(Stop.Sequence, .by_group = TRUE) %>%
    summarise(
      Direction = first(Direction),
      Start.Time = first(Scheduled.Time),
      .groups = "drop"
    ) %>%
    mutate(
      # wday() numbers Sunday as 1 and Saturday as 7
      Day.Type = if_else(wday(Date) %in% c(1, 7), "Weekend", "Weekday"),
      Start.Hour = hour(Start.Time),
      Time.Period = case_when(
        Start.Hour < 5 ~ "Overnight",
        Start.Hour < 9 ~ "AM Peak",
        Start.Hour < 15 ~ "Midday",
        Start.Hour < 19 ~ "PM Peak",
        TRUE ~ "Evening"
      ),
      Time.Period = factor(
        Time.Period,
        levels = c("Overnight", "AM Peak", "Midday", "PM Peak", "Evening")
      )
    )
}
