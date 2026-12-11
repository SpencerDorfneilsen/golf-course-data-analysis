# Golf Course Data Analysis

A beginner R project analyzing golf data, in two parts:

1. **Hole simulator** (an interactive Shiny app): should you hit Driver or 3 wood off the tee?
2. **Masters history**: how have winning scores changed since 1934?

## 1. Hole simulator: Driver or 3 wood?

![Hole simulator](output/hole_simulator_screenshot.jpg)

The app plays each hole a thousand times with each club, shot by shot:

1. **Tee shot:** each ball lands somewhere random, based on the club's average distance and left/right scatter.
2. **Approach shots:** from wherever the ball ends up, it aims at the pin. Longer shots miss by more (about 4.5% of the shot's length), and shots from the rough, bunkers or trees miss by more still. It keeps hitting until the ball is on or near the green.
3. **Short game and putting:** from there, it uses tour-average **expected strokes** to finish (the idea behind "strokes gained").

This is a **Monte Carlo simulation**. It shows the real trade-off: Driver leaves a shorter approach (e.g. 155 yards instead of 185) but finds more trouble off the tee.

There are two holes, both par 4s:
- **The Pond** (438 yds): bends right around a pond, with a fairway bunker where long drives land.
- **The Bunkers** (386 yds): lined with trees, with cross bunkers in the Driver landing zone.

You can:
- change each club's distance and scatter, and where you aim
- change approach accuracy and how much harder the rough and bunkers make approaches
- see shot paths, tee-shot landing spots and yardage markers (100/150/200)
- turn on a color map showing expected strokes from every spot
- click anywhere on the hole to see what a ball there is worth

Results per club: expected score, approach distance left, fairways hit, greens in regulation, proximity to the hole, and trouble off the tee.

**Run it:** open `app.R` in RStudio and click **Run App**. It needs the `shiny` package: `install.packages("shiny")`.

**Calibration:** the approach scatter was tuned so that a simulated approach from the fairway averages about the same as the tour baseline (130 yds: 2.90 simulated vs 2.88 baseline; 176 yds: 3.05 vs 3.06). The baseline values are rounded estimates in the spirit of the published PGA Tour strokes-gained data, not official numbers.

## 2. Masters history

![Masters winning scores](output/masters_winning_scores.png)

### What I found (so far)

- Winning scores have improved over time. The average winning score was about **5 under par in the 1930s** and is about **12 under par in the 2020s**.
- Jack Nicklaus has the most wins (6), followed by Tiger Woods (5) and Arnold Palmer (4).
- 18 of the 90 tournaments have been decided by a playoff.

## How it works

| File | What it does |
|---|---|
| `app.R` | The hole simulator app (layout and interactivity) |
| `R/hole_model.R` | The simulator's model: hole designs, shot-by-shot simulation, expected strokes |
| `R/01_scrape_masters.R` | Scrapes the champions table from Wikipedia with `rvest`, cleans it, and saves `data/masters_champions.csv` |
| `R/02_explore_masters.R` | Summarizes the data and makes the chart in `output/` |

## How to run it

1. Open `golf-analysis.Rproj` in RStudio.
2. Install the packages once: `install.packages(c("rvest", "dplyr", "readr", "ggplot2"))`
3. Source `R/01_scrape_masters.R`, then `R/02_explore_masters.R`.

## Data source

[List of Masters Tournament champions](https://en.wikipedia.org/wiki/List_of_Masters_Tournament_champions), Wikipedia, licensed [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/).

## Ideas for next steps

- Add the other three majors (PGA Championship, U.S. Open, The Open)
- Compare winners' ages over time
- Simulator: par 3s and par 5s (with lay-ups), wind, a "skill level" setting
- Add my own round data
