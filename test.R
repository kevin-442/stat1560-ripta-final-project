library(tidyverse)
library(lubridate)

tz <- "America/New_York"

trips <- trips %>%
  mutate(
    hour = hour(Start.Time), 
    day_type  = case_when(
        wday(Date) == (1 || 7) ~ "Weekend",
        TRUE ~ "Weekday"
    )
  )