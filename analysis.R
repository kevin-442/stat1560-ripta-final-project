source("clean_data.R")
source("allocation.R")
source("simulation.R")
source("visualization.R")

trips <- clean_data("data/ridership_simulated.csv",
                    "data/otp_simulated.csv")

info <- allocate_buses(trips)
check(info)

set.seed(1560)

# ==== Tests for Weekdays ==== #
sims <- simulate_waits(info, day_type = "Weekday", n_days = 100)

# average performance of each plan
plan_summary <- summarise_sims(sims)
print(plan_summary)

# paired tests on mean wait, same simulated days
current_vs_proportional <- compare_plans(sims, "current", "proportional")
equal_vs_proportional <- compare_plans(sims, "equal", "proportional")
print(current_vs_proportional)
print(equal_vs_proportional)
greedy_vs_proportional <- compare_plans(sims, "greedy", "proportional")
print(greedy_vs_proportional)

plot_metrics(sims)
plot_tradeoff(sims)
plot_paired_diff(sims, "current", "proportional")
plot_paired_diff(sims, "greedy", "proportional")
plot_allocation(info)
ggsave("figures/weekday_metrics.png", plot_metrics(sims), width = 9, height = 6)

# ==== Tests for Weekends ==== #
sims_we <- simulate_waits(info, day_type = "Weekend", n_days = 100)

# average performance of each plan
plan_summary <- summarise_sims(sims_we)
print(plan_summary)

# paired tests on mean wait, same simulated days
current_vs_proportional <- compare_plans(sims_we, "current", "proportional")
equal_vs_proportional <- compare_plans(sims_we, "equal", "proportional")
print(current_vs_proportional)
print(equal_vs_proportional)
greedy_vs_proportional <- compare_plans(sims_we, "greedy", "proportional")
print(greedy_vs_proportional)

plot_metrics(sims_we)
plot_tradeoff(sims_we)
plot_paired_diff(sims_we, "current", "proportional")
plot_paired_diff(sims_we, "greedy", "proportional")
plot_allocation(info, day_type = "Weekend")
ggsave("figures/weekend_metrics.png", plot_metrics(sims_we), width = 9, height = 6)
