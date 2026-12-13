source("clean_data.R")
source("allocation.R")
source("simulation.R")

trips <- clean_data("data/ridership_simulated_january.csv",
                    "data/otp_simulated_january.csv")

info <- allocate_buses(trips)
check(info)

set.seed(1560)
sims <- simulate_waits(info, day_type = "Weekday", n_days = 100)

sims %>%
  group_by(plan) %>%
  summarise(mean_wait = mean(mean_wait), p90_wait = mean(p90_wait),
            max_load = mean(max_load), sd_load = mean(sd_load),
            missed = mean(missed))

# paired comparison on the same days: current vs proportional
paired <- sims %>%
  select(day, plan, mean_wait) %>%
  pivot_wider(names_from = plan, values_from = mean_wait) %>%
  mutate(diff = current - proportional)
t.test(paired$diff)

# equal vs proportional
paired <- sims %>%
  select(day, plan, mean_wait) %>%
  pivot_wider(names_from = plan, values_from = mean_wait) %>%
  mutate(diff = equal - proportional)
t.test(paired$diff)

check(info)
sims %>% group_by(plan) %>% summarise(across(c(mean_wait, p90_wait, max_load, sd_load, missed), mean))