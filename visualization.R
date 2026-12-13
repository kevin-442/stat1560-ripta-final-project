library(tidyverse)

#' Distribution of each metric across simulated days, by plan
plot_metrics <- function(sims) {
  labels <- c(mean_wait = "Mean wait (min)",
              p90_wait = "90th percentile wait (min)",
              max_load = "Max passengers on a bus",
              sd_load = "SD of passengers per bus",
              missed = "Passengers who missed their bus")
  
  sims %>%
    mutate(plan = factor(plan, levels = unique(plan))) %>%
    pivot_longer(all_of(names(labels)), names_to = "metric", values_to = "value") %>%
    ggplot(aes(plan, value, fill = plan)) +
    geom_boxplot(show.legend = FALSE) +
    facet_wrap(~ metric, scales = "free_y",
               labeller = labeller(metric = labels)) +
    labs(x = NULL, y = NULL,
         title = "Plan performance across simulated days") +
    theme_minimal()
}

#' Tradeoff between waiting time and crowding
plot_tradeoff <- function(sims, crowding = "max_load") {
  summarise_sims(sims) %>%
    ggplot(aes(mean_wait, .data[[crowding]], label = plan, colour = plan)) +
    geom_point(size = 3, show.legend = FALSE) +
    geom_text(vjust = -1, show.legend = FALSE) +
    labs(x = "Mean wait (min)", y = crowding,
         title = "Waiting time vs. crowding (lower is better on both)") +
    theme_minimal()
}

#' Distribution of the daily difference in mean wait between two plans
plot_paired_diff <- function(sims, plan_a, plan_b) {
  paired <- sims %>%
    select(day, plan, mean_wait) %>%
    pivot_wider(names_from = plan, values_from = mean_wait) %>%
    mutate(diff = .data[[plan_a]] - .data[[plan_b]])
  
  ggplot(paired, aes(diff)) +
    geom_histogram(bins = 20, fill = "grey70", colour = "white") +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_vline(xintercept = mean(paired$diff), colour = "red") +
    labs(x = paste("Mean wait:", plan_a, "-", plan_b, "(min)"),
         y = "Simulated days",
         title = "Daily difference in mean wait",
         subtitle = "Dashed = no difference, red = average difference") +
    theme_minimal()
}

#' buses per hour under each plan for chosen routes
plot_allocation <- function(info, routes = NULL, day_type = "Weekday") {
  d <- filter(info, Day.Type == day_type)
  if (is.null(routes)) {
    routes <- d %>%
      group_by(Route) %>%
      summarise(total = sum(demand_per_day), .groups = "drop") %>%
      slice_max(total, n = 4) %>%
      pull(Route)
  }
  
  d %>%
    filter(Route %in% routes) %>%
    pivot_longer(any_of(c("current", "equal", "proportional", "greedy")),
                 names_to = "plan", values_to = "trips") %>%
    ggplot(aes(hour, trips, colour = plan)) +
    geom_line() +
    geom_point() +
    facet_wrap(~ Route) +
    labs(x = "Hour of day", y = "Trips per hour", colour = "Plan",
         title = paste(day_type, "trips by plan")) +
    theme_minimal()
}