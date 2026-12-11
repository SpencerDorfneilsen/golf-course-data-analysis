# Golf Course Data Analysis

A beginner R project analyzing golf data, in two parts:

1. **Hole simulator** (an interactive Shiny app): should you hit Driver or 3 wood off the tee?
2. **Masters history**: how have winning scores changed since 1934?

## 1. Hole simulator: Driver or 3 wood?

![Hole simulator](output/hole_simulator_screenshot.jpg)

The app "hits" hundreds of pretend tee shots with each club on a made-up par 4, with a fairway bunker, a pond and rough. Each shot lands somewhere random, based on the club's average distance and how much it scatters (a **Monte Carlo simulation**). For each landing spot, the app looks up how many strokes a tour player typically needs to finish the hole from there (an **expected strokes** model, the idea behind "strokes gained"). Averaging these shows which club gives the lower expected score.

You can:
- change each club's distance and left/right scatter
- change where you aim
- change how many extra strokes the rough and bunkers cost
- turn on a color map showing expected strokes from every spot
- click anywhere on the hole to see what a ball there is worth

**Run it:** open `app.R` in RStudio and click **Run App**. It needs the `shiny` package: `install.packages("shiny")`.

The expected-strokes values are rounded estimates in the spirit of the published PGA Tour strokes-gained baselines, not official numbers.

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
| `R/hole_model.R` | The simulator's model: hole shapes, shot scatter, expected strokes |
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
- Simulator: more holes, approach shots, a "skill level" setting
- Add my own round data
