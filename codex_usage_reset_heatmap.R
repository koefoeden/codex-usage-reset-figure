library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)

week_allowance <- 100
window_days <- 7
standard_daily_usage <- week_allowance / window_days

heatmap_data <- expand_grid(
  day = seq(0, window_days, length.out = 281),
  remaining = seq(0, week_allowance, length.out = 201)
) |>
  mutate(
    on_pace_usage = standard_daily_usage * (window_days - day),
    change = on_pace_usage - remaining
  )

profile_data <- tibble(day = seq(0, window_days, length.out = 501)) |>
  mutate(
    Eager = week_allowance * (1 - day / window_days)^2,
    Steady = week_allowance * (1 - day / window_days),
    Late = week_allowance * (1 - (day / window_days)^2)
  ) |>
  pivot_longer(-day, names_to = "profile", values_to = "remaining") |>
  mutate(
    profile = factor(profile, levels = c("Eager", "Steady", "Late")),
    on_pace_usage = standard_daily_usage * (window_days - day),
    change = on_pace_usage - remaining,
    change = if_else(abs(change) < 1e-10, 0, change)
  )

profile_colours <- c(
  Eager = "#D99A00",
  Steady = "#252525",
  Late = "#7A3E9D"
)

effect_levels <- c("Advantage", "No effect", "Disadvantage")

remaining_usage <- function(profile, day) {
  case_when(
    profile == "Eager" ~ week_allowance * (1 - day / window_days)^2,
    profile == "Steady" ~ week_allowance * (1 - day / window_days),
    profile == "Late" ~ week_allowance * (1 - (day / window_days)^2)
  )
}

reset_day <- 3.5

reset_points <- expand_grid(
  day = reset_day,
  profile = factor(names(profile_colours), levels = names(profile_colours))
) |>
  mutate(
    remaining = remaining_usage(profile, day),
    on_pace_usage = standard_daily_usage * (window_days - day),
    change = on_pace_usage - remaining,
    change = if_else(abs(change) < 1e-10, 0, change),
    effect = factor(
      case_when(
        change > 1e-9 ~ "Advantage",
        change < -1e-9 ~ "Disadvantage",
        TRUE ~ "No effect"
      ),
      levels = effect_levels
    )
  )

reset_labels <- tibble(
  day = reset_day,
  label = "Reset\n(day 3.5)"
)

arrow_data <- reset_points |>
  filter(profile != "Steady") |>
  mutate(
    label_x = day + 0.22,
    label_y = (remaining + on_pace_usage) / 2,
    label = if_else(
      abs(change - round(change)) < 1e-8,
      sprintf("%+.0f p.p.", change),
      sprintf("%+.1f p.p.", change)
    )
  )

profile_labels <- tibble(
  profile = factor(c("Eager", "Steady", "Late"), levels = names(profile_colours)),
  day = c(0.9, 2.0, 1.4)
) |>
  mutate(
    remaining = remaining_usage(profile, day),
    label = if_else(
      profile == "Steady",
      "Steady spender\n(net effect = 0)",
      paste(profile, "spender")
    )
  )

profile_directions <- tibble(
  profile = factor(names(profile_colours), levels = names(profile_colours)),
  x = 2.25,
  xend = 2.55
) |>
  mutate(
    y = remaining_usage(profile, x),
    yend = remaining_usage(profile, xend)
  )

bezier_points <- function(t) {
  start <- c(x = reset_day, y = week_allowance / 2)
  control <- c(x = 2.4, y = -5)
  end <- c(x = 0.05, y = 99.5)

  tibble(
    x = (1 - t)^2 * start[["x"]] + 2 * (1 - t) * t * control[["x"]] + t^2 * end[["x"]],
    y = (1 - t)^2 * start[["y"]] + 2 * (1 - t) * t * control[["y"]] + t^2 * end[["y"]]
  )
}

reset_curve <- bezier_points(seq(0, 1, length.out = 151))
reset_directions <- bind_cols(
  bezier_points(c(0.34, 0.68)),
  bezier_points(c(0.41, 0.75)) |>
    rename(xend = x, yend = y)
)

effect_bezier_points <- function(profile_name, t) {
  point <- filter(arrow_data, profile == profile_name)
  start <- c(x = point$day, y = point$remaining)
  control <- c(x = point$day + 0.32, y = point$label_y)
  end <- c(x = point$day, y = point$on_pace_usage)

  tibble(
    profile = point$profile,
    x = (1 - t)^2 * start[["x"]] + 2 * (1 - t) * t * control[["x"]] + t^2 * end[["x"]],
    y = (1 - t)^2 * start[["y"]] + 2 * (1 - t) * t * control[["y"]] + t^2 * end[["y"]]
  )
}

effect_curves <- bind_rows(
  effect_bezier_points("Eager", seq(0, 1, length.out = 101)),
  effect_bezier_points("Late", seq(0, 1, length.out = 101))
)
effect_directions <- bind_rows(lapply(c("Eager", "Late"), function(profile_name) {
  bind_cols(
    effect_bezier_points(profile_name, 0.4),
    effect_bezier_points(profile_name, 0.54) |>
      select(xend = x, yend = y)
  )
}))

shared_theme <- theme_minimal(base_size = 11.5) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 9.5, colour = "#4D4D4D"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = alpha("white", 0.35), linewidth = 0.35),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom",
    legend.box = "horizontal",
    plot.margin = margin(8, 8, 8, 8)
  )

figure_caption <- paste(
  paste0(
    "A reset replaces the remaining balance with 100% and restarts the seven-day timer; ",
    "the gray return arrow shows this loop back to day 0/100%."
  ),
  paste0(
    "Net quota effect = immediate top-up − prorated delayed-refill cost = ",
    "(100% − usage remaining) − (100% / 7 days × days elapsed). Values are percentage points (p.p.)."
  ),
  paste0(
    "The 14.3 p.p./day term is a steady-time accounting benchmark, not a daily accrual or cap; ",
    "a negative value is a disadvantage relative to the ordinary schedule, not an immediate fall in displayed balance."
  ),
  "Profiles are illustrative and each uses exactly 100% over seven days; the reset's net value depends on prior spending pace.",
  sep = "\n"
)

heatmap <- ggplot(heatmap_data, aes(day, remaining, fill = change)) +
  geom_raster(interpolate = TRUE) +
  geom_vline(
    xintercept = reset_day,
    linetype = "dashed",
    linewidth = 0.75,
    colour = "#333333"
  ) +
  geom_line(
    data = profile_data,
    aes(colour = profile),
    linewidth = 1.45
  ) +
  geom_segment(
    data = profile_directions,
    aes(x = x, xend = xend, y = y, yend = yend, colour = profile),
    linewidth = 1.45,
    arrow = grid::arrow(length = grid::unit(2.1, "mm"), type = "closed"),
    inherit.aes = FALSE,
    show.legend = FALSE
  ) +
  geom_path(
    data = reset_curve,
    aes(x, y),
    linewidth = 1,
    colour = "#686868",
    alpha = 0.9,
    arrow = grid::arrow(length = grid::unit(3, "mm"), type = "closed"),
    inherit.aes = FALSE
  ) +
  geom_segment(
    data = reset_directions,
    aes(x = x, xend = xend, y = y, yend = yend),
    linewidth = 1,
    colour = "#686868",
    alpha = 0.9,
    arrow = grid::arrow(length = grid::unit(2.4, "mm"), type = "closed"),
    inherit.aes = FALSE
  ) +
  annotate(
    "label",
    x = 1.5,
    y = 44,
    label = "RESET STARTS A NEW CYCLE",
    colour = "#686868",
    fill = alpha("white", 0.9),
    fontface = "bold",
    size = 3.25,
    linewidth = 0.25,
    label.padding = grid::unit(0.16, "lines")
  ) +
  geom_point(
    data = reset_points,
    aes(day, remaining, colour = profile),
    shape = 21,
    fill = "white",
    size = 3.2,
    stroke = 1.2,
    inherit.aes = FALSE,
    show.legend = FALSE
  ) +
  geom_path(
    data = effect_curves,
    aes(x, y, colour = profile, group = profile),
    linewidth = 1.1,
    lineend = "round",
    arrow = grid::arrow(length = grid::unit(2.5, "mm"), type = "closed"),
    inherit.aes = FALSE,
    show.legend = FALSE
  ) +
  geom_segment(
    data = effect_directions,
    aes(x = x, xend = xend, y = y, yend = yend, colour = profile),
    linewidth = 1.1,
    lineend = "round",
    arrow = grid::arrow(length = grid::unit(2, "mm"), type = "closed"),
    inherit.aes = FALSE,
    show.legend = FALSE
  ) +
  geom_label(
    data = arrow_data,
    aes(x = label_x, y = label_y, label = label, colour = profile),
    hjust = 0,
    fill = alpha("white", 0.9),
    fontface = "bold",
    size = 3.3,
    linewidth = 0.2,
    label.padding = grid::unit(0.13, "lines"),
    inherit.aes = FALSE,
    show.legend = FALSE
  ) +
  geom_label(
    data = profile_labels,
    aes(label = label, colour = profile),
    fill = alpha("white", 0.92),
    fontface = "bold",
    size = 3.5,
    linewidth = 0.25,
    label.padding = grid::unit(0.18, "lines"),
    show.legend = FALSE
  ) +
  geom_label(
    data = reset_labels,
    aes(day, 98, label = label),
    vjust = 1,
    fill = "#333333",
    colour = "white",
    fontface = "bold",
    size = 3.2,
    linewidth = 0,
    label.padding = grid::unit(0.24, "lines"),
    inherit.aes = FALSE
  ) +
  annotate(
    "text",
    x = 2.15,
    y = 18,
    label = "SPENT AHEAD OF STEADY PACE",
    colour = "white",
    fontface = "bold",
    size = 4.1
  ) +
  annotate(
    "text",
    x = 2.15,
    y = 13,
    label = "Top-up outweighs delayed-refill cost",
    colour = alpha("white", 0.95),
    size = 3.65
  ) +
  annotate(
    "text",
    x = 5.0,
    y = 91,
    label = "SAVED USAGE RELATIVE TO STEADY PACE",
    colour = "white",
    fontface = "bold",
    size = 4.1
  ) +
  annotate(
    "text",
    x = 5.0,
    y = 86,
    label = "Delayed-refill cost outweighs top-up",
    colour = alpha("white", 0.95),
    size = 3.65
  ) +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-100, 100),
    breaks = c(-100, -50, 0, 50, 100),
    labels = c("-100", "-50", "0", "+50", "+100"),
    name = "Net quota effect vs steady 100% / 7-day schedule (p.p.)"
  ) +
  scale_colour_manual(values = profile_colours, guide = "none") +
  scale_x_continuous(breaks = 0:7, expand = expansion(mult = 0)) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    labels = label_percent(scale = 1),
    expand = expansion(mult = 0)
  ) +
  coord_cartesian(xlim = c(0, 7), ylim = c(0, 100)) +
  labs(
    title = "A reset restarts the weekly cycle, but its net value depends on prior spending",
    subtitle = "Arrowheads show the cycle: spending moves right, while a reset loops back to day 0/100%",
    x = "Days elapsed in original 7-day window",
    y = "Weekly usage remaining (p.p.)",
    caption = figure_caption
  ) +
  guides(
    fill = guide_colourbar(
      order = 1,
      direction = "horizontal",
      barwidth = grid::unit(95, "mm"),
      barheight = grid::unit(5, "mm"),
      title.position = "top"
    )
  ) +
  shared_theme +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 19,
      colour = "#1A1A1A",
      margin = margin(b = 5)
    ),
    plot.subtitle = element_text(
      face = "bold",
      size = 12.5,
      colour = "#444444",
      margin = margin(b = 10)
    ),
    plot.caption = element_text(
      size = 8.5,
      colour = "#555555",
      hjust = 0,
      lineheight = 1.15,
      margin = margin(t = 10)
    ),
    legend.position = "bottom",
    legend.justification = "center",
    legend.box.just = "center"
  )

figure <- heatmap

script_path <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
output_dir <- dirname(normalizePath(script_path))

ggsave(
  filename = file.path(output_dir, "codex_usage_reset_heatmap.png"),
  plot = figure,
  width = 14,
  height = 8,
  dpi = 220,
  device = ragg::agg_png,
  bg = "white"
)
