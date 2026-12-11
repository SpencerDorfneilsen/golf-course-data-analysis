# Golf Course Data Analysis

A beginner R project analyzing professional golf data. It starts with the **Masters Tournament**: how have winning scores changed since 1934?

![Masters winning scores](output/masters_winning_scores.png)

## What I found (so far)

- Winning scores have improved over time. The average winning score was about **5 under par in the 1930s** and is about **12 under par in the 2020s**.
- Jack Nicklaus has the most wins (6), followed by Tiger Woods (5) and Arnold Palmer (4).
- 18 of the 90 tournaments have been decided by a playoff.

## How it works

| File | What it does |
|---|---|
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
- Build an interactive Shiny app
- Add my own round data
