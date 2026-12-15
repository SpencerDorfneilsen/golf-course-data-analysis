# Golf Course Data Analysis

A beginner R project analyzing golf data, in four parts:

1. **Hole simulator** (an interactive Shiny app): which club should you hit off the tee, and where should you aim, for *your* game?
2. **Round tracker** (in the same app): log real rounds shot by shot and see where you gain and lose strokes.
3. **Course game plan** (in the same app): the best club, aim and plan for every hole on a course, as a printable PDF.
4. **Masters history**: how have winning scores changed since 1934?

## 1. Hole simulator: which club, and where to aim?

![Hole simulator](output/hole_simulator_screenshot.jpg)

The app plays each hole a thousand times with each club, shot by shot:

1. **Tee shot:** each ball lands somewhere random, based on the club's average distance and left/right scatter.
2. **Approach shots:** from wherever the ball ends up, it follows your **plan**: aim at the pin, the middle of the green, or in between, and either go for the green or lay up to a chosen yardage. Longer shots miss by more (about 4.5% of the shot's length), and shots from the rough, bunkers or trees miss by more still. It keeps hitting until the ball is on or near the green.
3. **Short game and putting:** from there, it uses tour-average **expected strokes** to finish (the idea behind "strokes gained").

This is a **Monte Carlo simulation**. It shows the real trade-off: Driver leaves a shorter approach (e.g. 155 yards instead of 185) but finds more trouble off the tee.

There are four built-in holes:
- **The Pond** (par 4, 438 yds): bends right around a pond, with a fairway bunker where long drives land.
- **The Bunkers** (par 4, 386 yds): lined with trees, with cross bunkers in the Driver landing zone.
- **The Creek** (par 5, 557 yds): a creek crosses the fairway about 90 yards short of the green. Go for it in two, or lay up?
- **The Island** (par 3, 162 yds): over a pond that guards the front and right of the green.

Tee shots are never planned to fly past the pin: with a longer club on a short hole, you swing easier (same scatter, shorter distance), like a real golfer would.

Balls in a pond take a drop beside it; balls in a creek that crosses the hole take a drop back on the line from the pin, like the real rule.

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

Then **Find best plan** takes that tee shot and tries 36 plans for the shots after it: where to aim approaches (pin, middle of the green, or in between), when to go for the green (whenever you can reach, from 200 or 170 yards, or never), and where to lay up (70, 100 or 120 yards). **Use this plan** copies the winner into the sidebar.

Example on The Creek: a tour pro scores best aiming at the pin and going for the green, while a 10 handicap does better aiming at the middle of the green and laying up to 120 yards when the green is out of reach.

### Build your own hole

The **Build a hole** tab lets you draw a hole, or trace a real one:

1. Take a satellite screenshot of a real hole (e.g. from Google Maps) and upload it. Or skip this and draw on a blank grid in yards.
2. Type the hole's name, par and scorecard yardage (tee to pin).
3. Click the tee and the pin, then trace the fairway, green, bunkers, water and out-of-bounds areas point by point. Add trees with one click each.
4. Save. The app uses the yardage to work out the scale, turns the hole so the tee-to-pin line runs left to right, and saves it to `holes/` as a `.json` file. It then appears in the Hole list.

Only the traced shapes are saved, not the screenshot. Keep screenshots in the `screenshots/` folder, which git ignores, because map imagery usually can't be republished.

**Run it:** open `app.R` in RStudio and click **Run App**. It needs a few packages: `install.packages(c("shiny", "png", "jpeg", "jsonlite"))`.

**Calibration:** the approach scatter was tuned so that a simulated approach from the fairway averages about the same as the tour baseline (130 yds: 2.90 simulated vs 2.88 baseline; 176 yds: 3.05 vs 3.06). The baseline values are rounded estimates in the spirit of the published PGA Tour strokes-gained data, not official numbers.

## 2. Round tracker: strokes gained

![My stats](output/stats_screenshot.jpg)

**Log a round** with one line per hole in a quick shorthand:

```
1 par4: T410 F152 G24 G3
2 par3: T175 S12 G6
3 par5: T530 R250P F95 G12 G2
```

Each shot is a letter for where it was hit from (**T**ee, **F**airway, **R**ough, **S**and, **X** recovery, **G**reen), followed by the distance to the hole: yards, or feet on the green. **P** after a shot adds a penalty stroke. The last shot is assumed holed. The app checks every line as you type and shows the round hole by hole before you save. Rounds are saved as tidy shot-level CSV files in `rounds/`.

To fix a mistake, pick the round from the **Round** menu: it loads back into the shorthand so you can edit and re-save it. **Remove this round** moves the file to `rounds/removed/` instead of deleting it, so you can get it back.

**My stats** calculates **strokes gained** for every shot:

> strokes gained = expected strokes before the shot − expected strokes after it − 1 − penalty strokes

You choose who to compare against (tour pro, scratch, or a 10, 20 or 30 handicap). It shows:
- strokes gained per 18 holes off the tee, on approach, around the green and putting, with your biggest strength and weakness
- a round-by-round trend chart
- strokes gained by distance (e.g. putts from 3–6 ft, approaches from 150–200 yds)
- your 10 costliest shots

Five **made-up example rounds** (in `examples/rounds/`) let you try it before logging your own. They switch off by default once you've saved a round.

**Amateur benchmarks:** for players below tour level, expected strokes are the tour baseline plus extra strokes that grow with distance (a 10 handicap needs about 0.85 more strokes than a pro from 450 yards, and fewer from closer in), plus a putting multiplier. For example, from a 400-yard tee: tour 4.00, 10 handicap 4.78, 30 handicap 5.92. These are rough estimates aimed at published amateur averages. The simulator uses the same model.

## 3. Course game plan

![Game plan](output/game_plan_screenshot.jpg)

The **Game plan** tab puts holes together into a **course** (the built-in Example Course, or your own from holes you built, saved in `courses/`). For the player chosen in the sidebar, it finds for every hole:
- the best tee club and aim, plus the next-best club
- the best plan for the next shots (where to aim approaches, when to go for the green, where to lay up)
- the expected score, and which hole is toughest for you

**Download PDF** makes a printable game plan to take to the course: a summary page, then one page per hole with the map, the recommended tee shot drawn on it, and the advice. See [an example for a 10 handicap](output/example_game_plan.pdf).

## 4. Masters history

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
| `R/rounds.R` | Reads the round shorthand, calculates strokes gained, saves and loads rounds |
| `R/course.R` | Courses, game plans, and the printable PDF |
| `R/draw_hole.R` | Draws holes and shots with ggplot2 (used by the app and the PDF) |
| `holes/`, `profiles/`, `rounds/`, `courses/` | Your saved holes, players, rounds and courses (created when you save the first one) |
| `examples/rounds/` | Made-up example rounds for trying the stats page |
| `tests/` | Automated tests (run with `Rscript tests/run_tests.R`) |
| `masters/01_scrape_masters.R` | Scrapes the champions table from Wikipedia with `rvest`, cleans it, and saves `data/masters_champions.csv` |
| `masters/02_explore_masters.R` | Summarizes the data and makes the chart in `output/` |

The Masters scripts live in `masters/` rather than `R/`, because Shiny automatically runs every file in `R/` when the app starts.

## How to run it

1. Open `golf-analysis.Rproj` in RStudio.
2. Install the packages once: `install.packages(c("shiny", "ggplot2", "gridExtra", "png", "jpeg", "jsonlite", "testthat", "rvest", "dplyr", "readr"))`
3. **App:** open `app.R` and click **Run App**.
4. **Masters analysis:** source `masters/01_scrape_masters.R`, then `masters/02_explore_masters.R`.
5. **Tests:** run `Rscript tests/run_tests.R` from the project folder.

## Data source

[List of Masters Tournament champions](https://en.wikipedia.org/wiki/List_of_Masters_Tournament_champions), Wikipedia, licensed [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/).

## Ideas for next steps

- Add the other three majors (PGA Championship, U.S. Open, The Open)
- Compare winners' ages over time
- Simulator: wind, editing saved holes, more clubs (wedges)
- Round tracker: link rounds to built holes, club used per shot, import launch monitor data
