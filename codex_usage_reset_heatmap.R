library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)

week_allowance <- 100
window_days <- 7
standard_daily_usage <- week_allowance / window_days

heatmap_data <- expand_grid(
  day = seq(0, window_days, length.out = 701),
  remaining = seq(0, week_allowance, length.out = 501)
) |>
  mutate(
    on_pace_usage = standard_daily_usage * (window_days - day),
    change = on_pace_usage - remaining
  )

profile_data <- tibble(day = seq(0, window_days, length.out = 1001)) |>
  mutate(
    Eager = week_allowance * (1 - day / window_days)^2,
    Timely = week_allowance * (1 - day / window_days),
    Late = week_allowance * (1 - (day / window_days)^2)
  ) |>
  pivot_longer(-day, names_to = "profile", values_to = "remaining") |>
  mutate(
    profile = factor(profile, levels = c("Eager", "Timely", "Late")),
    on_pace_usage = standard_daily_usage * (window_days - day),
    change = on_pace_usage - remaining,
    change = if_else(abs(change) < 1e-10, 0, change)
  )

profile_colours <- c(
  Eager = "#D99A00",
  Timely = "#252525",
  Late = "#7A3E9D"
)

effect_colours <- c(
  Advantage = "#2166AC",
  `No effect` = "#777777",
  Disadvantage = "#B2182B"
)

reset_days <- c(3.5, 6)

reset_points <- expand_grid(
  day = reset_days,
  profile = factor(names(profile_colours), levels = names(profile_colours))
) |>
  mutate(
    remaining = case_when(
      profile == "Eager" ~ week_allowance * (1 - day / window_days)^2,
      profile == "Timely" ~ week_allowance * (1 - day / window_days),
      profile == "Late" ~ week_allowance * (1 - (day / window_days)^2)
    ),
    on_pace_usage = standard_daily_usage * (window_days - day),
    change = on_pace_usage - remaining,
    change = if_else(abs(change) < 1e-10, 0, change),
    effect = factor(
      case_when(
        change > 1e-9 ~ "Advantage",
        change < -1e-9 ~ "Disadvantage",
        TRUE ~ "No effect"
      ),
      levels = names(effect_colours)
    )
  )

reset_labels <- tibble(
  day = reset_days,
  label = c("Reset A\n(day 3.5)", "Reset B\n(day 6)")
)

arrow_data <- reset_points |>
  filter(profile != "Timely") |>
  mutate(
    arrow_x = day + if_else(profile == "Eager", 0.06, 0.12),
    label_x = day + 0.19,
    label_y = (remaining + on_pace_usage) / 2,
    label = if_else(
      abs(change - round(change)) < 1e-8,
      sprintf("%+.0f pp", change),
      sprintf("%+.1f pp", change)
    )
  )

profile_labels <- tibble(
  profile = factor(c("Eager", "Timely", "Late"), levels = names(profile_colours)),
  day = c(0.9, 2.0, 1.4)
) |>
  mutate(
    remaining = case_when(
      profile == "Eager" ~ week_allowance * (1 - day / window_days)^2,
      profile == "Timely" ~ week_allowance * (1 - day / window_days),
      profile == "Late" ~ week_allowance * (1 - (day / window_days)^2)
    ),
    label = if_else(
      profile == "Timely",
      "Timely spender\n(net effect = 0)",
      paste(profile, "spender")
    )
  )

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
    "gray arrows show this return to day 0/100%."
  ),
  paste0(
    "Net quota effect = immediate top-up − prorated delayed-refill cost = ",
    "(100% − usage remaining) − (100% / 7 days × days elapsed). Values are percentage points (pp)."
  ),
  paste0(
    "The 14.3 pp/day term is a steady-time accounting benchmark, not a daily accrual or cap; ",
    "a negative value is a disadvantage relative to the ordinary schedule, not an immediate fall in displayed balance."
  ),
  "Profiles are illustrative and each uses exactly 100% over seven days; the reset's net value depends on prior spending pace.",
  sep = "\n"
)

heatmap <- ggplot(heatmap_data, aes(day, remaining, fill = change)) +
  geom_raster() +
  geom_vline(
    xintercept = reset_days,
    linetype = "dashed",
    linewidth = 0.75,
    colour = "#333333"
  ) +
  geom_line(
    data = profile_data,
    aes(colour = profile),
    linewidth = 1.45
  ) +
  geom_curve(
    data = filter(reset_points, profile == "Timely", day == reset_days[[1]]),
    aes(x = day, y = remaining, xend = 0.05, yend = 99.5),
    curvature = -0.28,
    linewidth = 0.9,
    colour = "#686868",
    alpha = 0.85,
    arrow = grid::arrow(length = grid::unit(2.8, "mm"), type = "closed"),
    inherit.aes = FALSE
  ) +
  geom_curve(
    data = filter(reset_points, profile == "Timely", day == reset_days[[2]]),
    aes(x = day, y = remaining, xend = 0.16, yend = 98.3),
    curvature = -0.2,
    linewidth = 0.9,
    colour = "#686868",
    alpha = 0.85,
    arrow = grid::arrow(length = grid::unit(2.8, "mm"), type = "closed"),
    inherit.aes = FALSE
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
  geom_segment(
    data = arrow_data,
    aes(
      x = arrow_x,
      xend = arrow_x,
      y = remaining,
      yend = on_pace_usage,
      colour = effect
    ),
    linewidth = 1.1,
    lineend = "round",
    arrow = grid::arrow(length = grid::unit(2.5, "mm"), type = "closed"),
    inherit.aes = FALSE,
    show.legend = FALSE
  ) +
  geom_label(
    data = arrow_data,
    aes(x = label_x, y = label_y, label = label, colour = effect),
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
    label = "SAVED USAGE RELATIVE TO PACE",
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
    name = "Net quota effect vs steady 100% / 7-day schedule (pp)"
  ) +
  scale_colour_manual(values = c(profile_colours, effect_colours), guide = "none") +
  scale_x_continuous(breaks = 0:7, expand = expansion(mult = 0)) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    labels = label_percent(scale = 1),
    expand = expansion(mult = 0)
  ) +
  coord_cartesian(xlim = c(0, 7), ylim = c(0, 100)) +
  labs(
    title = "A reset restarts the weekly cycle—but its net value depends on prior spending",
    subtitle = "Gray arrows return to day 0/100%; blue and red arrows show the net quota effect relative to steady pacing",
    x = "Days elapsed in original 7-day window",
    y = "Weekly usage remaining",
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
  bg = "white"
)

ggsave(
  filename = file.path(output_dir, "codex_usage_reset_heatmap.pdf"),
  plot = figure,
  width = 14,
  height = 8,
  device = cairo_pdf,
  bg = "white"
)

print(select(reset_points, day, profile, change, effect))
