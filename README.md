# Golf Course Data Analysis

A beginner R project analyzing golf data, in two parts:

1. **Hole simulator** (an interactive Shiny app): which club should you hit off the tee, and where should you aim, for *your* game?
2. **Masters history**: how have winning scores changed since 1934?

## 1. Hole simulator: which club, and where to aim?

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

### Your game: skill level and bag

The **My bag** tab sets who is playing:

- **Skill level** (tour pro, scratch, 10, 20 or 30 handicap) changes how accurate approach shots are and how many strokes the short game and putting take. For example, from 150 yards in the fairway the simulation gives about 2.98 strokes for a tour pro, 3.40 for a 10 handicap and 4.06 for a 30 handicap.
- **Your clubs:** average distance and scatter (long/short and left/right) for Driver, 3 wood, hybrid, 5 iron, 7 iron and 9 iron. Untick clubs you don't carry. "Use typical clubs for this level" fills in starting values.
- **Save player** stores the profile in `profiles/`, and you pick players from the sidebar.

The amateur numbers are rough estimates scaled from the tour baselines toward published amateur averages, not official data.

### Best strategy

The **Best strategy** tab tries every club in your bag at aim points from 30 yards right to 30 yards left, and finds the combination with the lowest expected score. It shows a chart of expected score by aim for each club and draws the winning strategy on the hole.

### Build your own hole

The **Build a hole** tab lets you draw a hole, or trace a real one:

1. Take a satellite screenshot of a real hole (e.g. from Google Maps) and upload it. Or skip this and draw on a blank grid in yards.
2. Type the hole's name, par and scorecard yardage (tee to pin).
3. Click the tee and the pin, then trace the fairway, green, bunkers, water and out-of-bounds areas point by point. Add trees with one click each.
4. Save. The app uses the yardage to work out the scale, turns the hole so the tee-to-pin line runs left to right, and saves it to `holes/` as a `.json` file. It then appears in the Hole list.

Only the traced shapes are saved, not the screenshot. Keep screenshots in the `screenshots/` folder, which git ignores, because map imagery usually can't be republished.

**Run it:** open `app.R` in RStudio and click **Run App**. It needs a few packages: `install.packages(c("shiny", "png", "jpeg", "jsonlite"))`.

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
| `R/player.R` | Skill levels, typical bags, and saving/loading player profiles in `profiles/` |
| `R/hole_builder.R` | Turns a drawn or traced hole into a playable one; saves and loads `holes/*.json` |
| `holes/` | Holes you've built (created when you save your first one) |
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
- Simulator: smarter par 5 lay-ups, wind, a "skill level" setting, editing saved holes
- Add my own round data
