# 02_explore_masters.R
# -----------------------------------------------------------------------------
# Question: Have Masters winning scores gotten lower over time?
#
# What this script does:
#   1. Reads the CSV made by 01_scrape_masters.R
#   2. Prints a few quick summaries
#   3. Makes a chart of the winning score by year and saves it to output/
#
# Run 01_scrape_masters.R first, at least once.
# -----------------------------------------------------------------------------

library(dplyr)
library(readr)
library(ggplot2)  # makes charts

# 1. Read the data.
masters <- read_csv("data/masters_champions.csv", show_col_types = FALSE)

# 2. Quick summaries ----------------------------------------------------------

# Who has won the most?
most_wins <- masters |>
  count(champion, sort = TRUE, name = "wins") |>
  head(10)
print(most_wins)

# Average winning score in each decade.
# (year %/% 10) * 10 turns 1987 into 1980, 2024 into 2020, and so on.
by_decade <- masters |>
  mutate(decade = (year %/% 10) * 10) |>
  group_by(decade) |>
  summarise(
    tournaments     = n(),
    avg_to_par      = round(mean(to_par), 1),
    best_to_par     = min(to_par)
  )
print(by_decade)

# 3. Chart --------------------------------------------------------------------
# In golf, LOWER is better, so a line that goes down means winners are
# scoring better. Each dot is one year's winner. The blue line is a
# smoothed trend.

p <- ggplot(masters, aes(x = year, y = to_par)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_point(aes(shape = playoff), colour = "#1b5e20", size = 2) +
  geom_smooth(method = "loess", se = FALSE, colour = "#1565c0", formula = y ~ x) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1),
                     labels = c("Won outright", "Won in a playoff"),
                     name = NULL) +
  labs(
    title    = "Masters winning scores, 1934 to today",
    subtitle = "Score relative to par (lower is better). Dashed line = even par.",
    x        = "Year",
    y        = "Winning score to par",
    caption  = "Data: Wikipedia, List of Masters Tournament champions (CC BY-SA)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p)  # shows the chart in RStudio's Plots pane

ggsave("output/masters_winning_scores.png", p, width = 8, height = 5, dpi = 150)
cat("Chart saved to output/masters_winning_scores.png\n")
