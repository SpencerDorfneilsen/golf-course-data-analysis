# hole_model.R
# -----------------------------------------------------------------------------
# The "brain" behind the golf hole simulator (app.R uses these functions).
#
# Big idea: EXPECTED STROKES
#   From any spot on a golf course, a typical tour pro needs some average
#   number of strokes to finish the hole. For example, from 150 yards in the
#   fairway it's about 2.9 strokes; from 150 yards in the rough it's more,
#   because the rough makes the next shot harder.
#
#   So to judge a tee shot, we ask: "Where did the ball end up, and how many
#   strokes does it usually take to finish from there?"
#
#   Expected score for the hole = 1 (the tee shot) + expected strokes from
#   where the ball landed (+ any penalty strokes).
#
# To compare Driver vs 3 wood, we "hit" hundreds of pretend tee shots with
# each club (each one scattered randomly, like real shots) and average the
# expected scores. This is called a MONTE CARLO SIMULATION.
#
# Coordinates (all in yards):
#   x = distance down the hole from the tee (tee is at x = 0)
#   y = side to side (positive = golfer's LEFT, negative = golfer's RIGHT)
# -----------------------------------------------------------------------------


# 1. Baseline expected strokes -------------------------------------------------
# Approximate tour-pro averages, in the spirit of the published PGA Tour
# "strokes gained" baselines (Mark Broadie's research). They're rounded
# estimates, good enough for learning and comparing, not official numbers.

# From the FAIRWAY: distance to the hole in yards -> expected strokes to finish.
fairway_baseline <- data.frame(
  yards   = c(10,   20,   40,   60,   80,   100,  120,  140,  160,  180,
              200,  220,  240,  260,  300,  350,  400,  450),
  strokes = c(2.18, 2.40, 2.60, 2.70, 2.75, 2.80, 2.85, 2.91, 2.98, 3.08,
              3.19, 3.32, 3.45, 3.58, 3.75, 3.90, 4.00, 4.15)
)

# On the GREEN: distance to the hole in FEET -> expected putts.
green_baseline <- data.frame(
  feet    = c(1,    2,    3,    4,    5,    6,    8,    10,   15,   20,
              30,   40,   50,   60,   90),
  strokes = c(1.00, 1.01, 1.04, 1.13, 1.23, 1.34, 1.50, 1.61, 1.78, 1.87,
              1.98, 2.06, 2.14, 2.21, 2.40)
)

# approx() draws straight lines between the table's points, so we get a value
# for ANY distance (e.g. 150 yards sits halfway between 140 and 160).
# rule = 2 means "beyond the table's ends, use the end value".
fairway_strokes <- function(yards) {
  approx(fairway_baseline$yards, fairway_baseline$strokes, xout = yards, rule = 2)$y
}
putts_expected <- function(feet) {
  approx(green_baseline$feet, green_baseline$strokes, xout = feet, rule = 2)$y
}


# 2. The hole ------------------------------------------------------------------
# A made-up par 4 of about 425 yards that bends slightly right, with a bunker
# on the left where long drives land, a pond on the right, and a bunker
# beside the green.

# Helper: an ellipse (oval) or circle as a set of points.
make_ellipse <- function(cx, cy, rx, ry, n = 60) {
  angle <- seq(0, 2 * pi, length.out = n)
  data.frame(x = cx + rx * cos(angle), y = cy + ry * sin(angle))
}

# Helper: a fairway that follows a curving centre line.
make_fairway <- function(x_start, x_end, half_width, bend_start, bend_amount) {
  x <- seq(x_start, x_end, length.out = 40)
  centre <- ifelse(x < bend_start, 0,
                   -bend_amount * (x - bend_start) / (x_end - bend_start))
  data.frame(
    x = c(x, rev(x)),
    y = c(centre + half_width, rev(centre - half_width))
  )
}

make_hole <- function() {
  # Each shape gets an id and a type. The ORDER of `priority` matters: if a
  # ball is inside two shapes, the earlier type wins (water beats rough, etc.).
  shapes <- rbind(
    cbind(id = "fairway",         type = "fairway",
          make_fairway(210, 395, half_width = 17, bend_start = 260, bend_amount = 12)),
    cbind(id = "green",           type = "green",
          make_ellipse(420, -14, 14, 14)),
    cbind(id = "fairway_bunker",  type = "bunker",
          make_ellipse(285, 22, 14, 7)),
    cbind(id = "greenside_bunker", type = "bunker",
          make_ellipse(410, 6, 9, 6)),
    cbind(id = "pond",            type = "water",
          data.frame(x = c(250, 320, 320, 250), y = c(-28, -28, -70, -70)))
  )

  list(
    name     = "Demo par 4",
    par      = 4,
    tee      = c(x = 0, y = 0),
    pin      = c(x = 424, y = -16),
    shapes   = shapes,
    priority = c("water", "green", "bunker", "fairway"),
    # Anything inside these bounds that isn't another shape is rough.
    # Outside them is out of bounds (OB).
    bounds   = list(x = c(-10, 460), y = c(-75, 55)),
    # Where you drop after going in the water: just outside the pond,
    # on the fairway side (same distance down the hole).
    water_drop_y = -27
  )
}


# 3. Which surface is a ball on? ------------------------------------------------

# Is each point (px, py) inside the polygon? Uses the "ray casting" trick:
# draw a line from the point out to the right and count how many polygon
# edges it crosses. An odd number of crossings means the point is inside.
point_in_polygon <- function(px, py, poly_x, poly_y) {
  n <- length(poly_x)
  inside <- rep(FALSE, length(px))
  j <- n
  for (i in seq_len(n)) {
    crosses <- ((poly_y[i] > py) != (poly_y[j] > py)) &
      (px < (poly_x[j] - poly_x[i]) * (py - poly_y[i]) / (poly_y[j] - poly_y[i]) + poly_x[i])
    inside <- xor(inside, crosses)
    j <- i
  }
  inside
}

# Returns "fairway", "rough", "bunker", "water", "green" or "OB" for each ball.
classify_lie <- function(x, y, hole) {
  lie <- rep("rough", length(x))
  decided <- rep(FALSE, length(x))

  for (surface in hole$priority) {
    ids <- unique(hole$shapes$id[hole$shapes$type == surface])
    for (shape_id in ids) {
      s <- hole$shapes[hole$shapes$id == shape_id, ]
      hit <- !decided & point_in_polygon(x, y, s$x, s$y)
      lie[hit] <- surface
      decided <- decided | hit
    }
  }

  out <- x < hole$bounds$x[1] | x > hole$bounds$x[2] |
    y < hole$bounds$y[1] | y > hole$bounds$y[2]
  lie[out] <- "OB"
  lie
}


# 4. Expected strokes to finish from a spot ------------------------------------
# rough_penalty and sand_penalty are the EXTRA strokes those lies cost
# compared with the fairway. The app lets you change them with sliders.

strokes_to_finish <- function(x, y, lie, hole,
                              rough_penalty = 0.25, sand_penalty = 0.35) {
  yards_to_pin <- sqrt((x - hole$pin["x"])^2 + (y - hole$pin["y"])^2)

  # Water: 1 penalty stroke, then play from the drop spot in the rough.
  drop_yards <- sqrt((x - hole$pin["x"])^2 + (hole$water_drop_y - hole$pin["y"])^2)

  # Out of bounds: "stroke and distance" = 1 penalty stroke, then hit again
  # from the tee.
  tee_yards <- sqrt((hole$tee["x"] - hole$pin["x"])^2 + (hole$tee["y"] - hole$pin["y"])^2)

  strokes <- ifelse(lie == "green",   putts_expected(yards_to_pin * 3),  # yards -> feet
             ifelse(lie == "fairway", fairway_strokes(yards_to_pin),
             ifelse(lie == "rough",   fairway_strokes(yards_to_pin) + rough_penalty,
             ifelse(lie == "bunker",  fairway_strokes(yards_to_pin) + sand_penalty,
             ifelse(lie == "water",   1 + fairway_strokes(drop_yards) + rough_penalty,
             ifelse(lie == "OB",      1 + fairway_strokes(tee_yards),
                    NA))))))
  unname(strokes)
}


# 5. Hitting pretend tee shots ------------------------------------------------
# A club is described by its average total distance and how much it scatters:
#   sd_distance = how much shots vary in length (yards)
#   sd_side     = how much shots vary left/right (yards)
# "sd" is standard deviation: about 2 in 3 shots land within 1 sd of the
# average, and about 95% within 2 sd.

simulate_tee_shots <- function(club_name, distance, sd_distance, sd_side,
                               hole, n = 500, aim = 0,
                               rough_penalty = 0.25, sand_penalty = 0.35) {
  x <- rnorm(n, mean = distance, sd = sd_distance)  # random distances
  y <- rnorm(n, mean = aim,      sd = sd_side)      # random left/right misses
  lie <- classify_lie(x, y, hole)

  data.frame(
    club = club_name,
    x = x,
    y = y,
    lie = lie,
    # 1 for the tee shot itself, plus what it takes to finish from there.
    expected_score = 1 + strokes_to_finish(x, y, lie, hole, rough_penalty, sand_penalty)
  )
}

# One summary row per club: average score and where the shots ended up.
summarise_shots <- function(shots) {
  lies <- c("fairway", "rough", "bunker", "water", "OB")
  rows <- lapply(split(shots, shots$club), function(d) {
    pct <- sapply(lies, function(l) as.integer(round(100 * mean(d$lie == l))))
    data.frame(
      Club = d$club[1],
      `Expected score` = round(mean(d$expected_score), 2),
      `Fairway %` = pct[["fairway"]],
      `Rough %`   = pct[["rough"]],
      `Bunker %`  = pct[["bunker"]],
      `Water %`   = pct[["water"]],
      `OB %`      = pct[["OB"]],
      check.names = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out[order(out$`Expected score`), ]
}

# Expected strokes from every spot on the hole (for the colour map).
strokes_grid <- function(hole, rough_penalty = 0.25, sand_penalty = 0.35, step = 2) {
  grid <- expand.grid(
    x = seq(hole$bounds$x[1], hole$bounds$x[2], by = step),
    y = seq(hole$bounds$y[1], hole$bounds$y[2], by = step)
  )
  grid$lie <- classify_lie(grid$x, grid$y, hole)
  grid$strokes <- strokes_to_finish(grid$x, grid$y, grid$lie, hole,
                                    rough_penalty, sand_penalty)
  grid
}
