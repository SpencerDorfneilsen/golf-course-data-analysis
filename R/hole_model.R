# hole_model.R
# -----------------------------------------------------------------------------
# The "brain" behind the golf hole simulator (app.R uses these functions).
#
# How a simulated hole is played:
#   1. TEE SHOT with the club you pick (Driver or 3 wood). It lands somewhere
#      random, based on that club's average distance and scatter.
#   2. APPROACH SHOTS: from wherever the ball is, aim at the pin. The farther
#      away you are, the bigger the miss (a 180-yard shot scatters more than
#      a 130-yard shot). Rough, bunkers and trees make misses bigger still.
#      Keep hitting until the ball is on/near the green.
#   3. SHORT GAME: once the ball is on the green or within 40 yards, we stop
#      simulating and use EXPECTED STROKES (tour averages) to finish.
#
# Do this a thousand times per club and average the scores: a MONTE CARLO
# SIMULATION.
#
# Coordinates (all in yards):
#   x = distance down the hole from the tee (tee at x = 0)
#   y = side to side (positive = golfer's LEFT, negative = golfer's RIGHT)
# -----------------------------------------------------------------------------


# 1. Expected strokes (tour-average baselines) --------------------------------
# Approximate tour-pro averages, in the spirit of the published PGA Tour
# "strokes gained" baselines (Mark Broadie's research). Rounded estimates,
# good for learning and comparing, not official numbers.

# From the FAIRWAY: yards to the hole -> expected strokes to finish.
fairway_baseline <- data.frame(
  yards   = c(10,   20,   40,   60,   80,   100,  120,  140,  160,  180,
              200,  220,  240,  260,  300,  350,  400,  450,  500,  550,  600),
  strokes = c(2.18, 2.40, 2.60, 2.70, 2.75, 2.80, 2.85, 2.91, 2.98, 3.08,
              3.19, 3.32, 3.45, 3.58, 3.75, 3.90, 4.00, 4.15, 4.40, 4.60, 4.80)
)

# On the GREEN: feet to the hole -> expected putts.
green_baseline <- data.frame(
  feet    = c(1,    2,    3,    4,    5,    6,    8,    10,   15,   20,
              30,   40,   50,   60,   90),
  strokes = c(1.00, 1.01, 1.04, 1.13, 1.23, 1.34, 1.50, 1.61, 1.78, 1.87,
              1.98, 2.06, 2.14, 2.21, 2.40)
)

# approx() draws straight lines between the table's points, so we get a value
# for ANY distance. rule = 2 means "beyond the ends, use the end value".
fairway_strokes <- function(yards) {
  approx(fairway_baseline$yards, fairway_baseline$strokes, xout = yards, rule = 2)$y
}
putts_expected <- function(feet) {
  approx(green_baseline$feet, green_baseline$strokes, xout = feet, rule = 2)$y
}

# Expected strokes from the grass for a player of any skill:
#   tour average + grass_extra * share
# grass_extra is how many MORE strokes than a tour pro the player needs
# from 450 yards. Closer to the hole the gap shrinks (fewer shots left to
# go wrong), but never below a quarter of it (chipping still costs).
grass_strokes <- function(yards, p = default_params) {
  share <- 0.25 + 0.75 * pmin(yards, 450) / 450
  fairway_strokes(yards) + p$grass_extra * share
}

# Extra strokes, compared with the fairway, for finishing from other lies.
# Used for the short game (and the quick colour map).
lie_penalty <- c(tee = 0, fairway = 0, fringe = 0, rough = 0.25,
                 bunker = 0.35, trees = 0.60)

SHORT_GAME_YARDS <- 40   # inside this, we use expected strokes to finish


# 2. Drawing shapes -----------------------------------------------------------

# A wobbly oval ("blob"): real greens, bunkers and ponds aren't perfect
# circles. wobble adds bumps; stretch makes it longer one way; angle turns it.
make_blob <- function(cx, cy, r, stretch = c(1, 1), wobble = c(0.10, 0.06),
                      phase = c(0.5, 1.7), angle = 0, n = 90) {
  t  <- seq(0, 2 * pi, length.out = n + 1)[-1]
  rr <- r * (1 + wobble[1] * sin(2 * t + phase[1]) + wobble[2] * sin(3 * t + phase[2]))
  px <- rr * cos(t) * stretch[1]
  py <- rr * sin(t) * stretch[2]
  data.frame(x = cx + px * cos(angle) - py * sin(angle),
             y = cy + px * sin(angle) + py * cos(angle))
}

# A fairway that follows a curving centre line, gets wider and narrower,
# and has rounded ends.
make_fairway <- function(x_start, x_end, centre_fn, width_fn, n = 80) {
  x <- seq(x_start, x_end, length.out = n)
  end_round <- sqrt(pmin(1, (x - x_start) / 15, (x_end - x) / 15))
  half <- width_fn(x) * end_round
  data.frame(x = c(x, rev(x)),
             y = c(centre_fn(x) + half, rev(centre_fn(x) - half)))
}

# A line of trees: circles centred along a path (no randomness, so the hole
# looks the same every time).
make_tree_line <- function(xs, y_fn) {
  data.frame(x = xs, y = y_fn(xs), r = 5 + 2 * sin(xs * 0.91)^2)
}

# Puts all the pieces into one "hole" object.
build_hole <- function(name, par, pin, centre_fn, shapes, trees, bounds,
                       green_centre) {
  tee <- c(x = 0, y = 0)
  hole <- list(
    name      = name,
    par       = par,
    tee       = tee,
    pin       = pin,
    centre_fn = centre_fn,           # middle of the hole, used for water drops
    shapes    = shapes,
    trees     = trees,
    bounds    = bounds,
    # If a ball is inside two shapes, the earlier type in this list wins.
    # "ob" = an out-of-bounds area you drew (e.g. over a road or houses).
    priority  = c("ob", "water", "green", "fringe", "bunker", "trees", "tee", "fairway"),
    yards     = round(sqrt(sum((pin - tee)^2)))
  )
  hole$green_centre <- c(x = unname(green_centre[1]), y = unname(green_centre[2]))
  # Yardage markers: 100 (red), 150 (white), 200 (blue) yards from the green.
  hole$markers <- data.frame(
    yards = c(100, 150, 200),
    x     = green_centre[1] - c(100, 150, 200),
    colour = c("#d32f2f", "#ffffff", "#1565c0")
  )
  hole$markers$y <- centre_fn(hole$markers$x)
  hole$raster <- hole_raster(hole)   # the picture, made once
  hole
}

shape <- function(id, type, df) cbind(id = id, type = type, df)


# 3. The holes ----------------------------------------------------------------

# Hole 1: a 440-yard par 4 that bends right around a pond.
make_hole_pond <- function() {
  centre <- function(x) ifelse(x < 240, 0, -(x - 240)^2 / 1100)
  green_c <- c(432, -34)

  shapes <- rbind(
    shape("tee", "tee", data.frame(x = c(-7, 7, 7, -7), y = c(-5, -5, 5, 5))),
    shape("fairway", "fairway",
          make_fairway(215, 410, centre, function(x) 16 + 3 * sin(x / 35))),
    shape("fringe", "fringe",
          make_blob(green_c[1], green_c[2], 17.5, stretch = c(1.15, 1), angle = -0.5)),
    shape("green", "green",
          make_blob(green_c[1], green_c[2], 15, stretch = c(1.15, 1), angle = -0.5)),
    shape("fw_bunker", "bunker",
          make_blob(292, 25, 7, stretch = c(2, 1), phase = c(1, 2.5))),
    shape("front_bunker", "bunker",
          make_blob(414, -14, 5, stretch = c(1.6, 1), angle = -0.6)),
    shape("back_bunker", "bunker",
          make_blob(452, -50, 5, stretch = c(1.5, 1), angle = 0.8)),
    shape("pond", "water",
          make_blob(300, -50, 18, stretch = c(1.8, 1), wobble = c(0.12, 0.08)))
  )

  trees <- rbind(
    make_tree_line(seq(60, 470, by = 13), function(x) 44 + 5 * sin(x / 17)),
    make_tree_line(c(seq(60, 250, by = 13), seq(345, 470, by = 13)),
                   function(x) pmax(centre(x) - 38 - 3 * sin(x / 11), -78))
  )

  build_hole("Hole 1: The Pond", par = 4, pin = c(x = 437, y = -30),
             centre_fn = centre, shapes = shapes, trees = trees,
             bounds = list(x = c(-15, 480), y = c(-85, 62)),
             green_centre = green_c)
}

# Hole 2: a 390-yard par 4 lined with trees, with cross bunkers right where
# long drives land.
make_hole_bunkers <- function() {
  centre <- function(x) ifelse(x < 200, 0, (x - 200)^2 / 2500)
  green_c <- c(382, 14)

  shapes <- rbind(
    shape("tee", "tee", data.frame(x = c(-7, 7, 7, -7), y = c(-5, -5, 5, 5))),
    shape("fairway", "fairway",
          make_fairway(190, 362, centre, function(x) 15 + 2 * sin(x / 30))),
    shape("fringe", "fringe",
          make_blob(green_c[1], green_c[2], 15.5, stretch = c(1, 1.1), phase = c(2, 0.3))),
    shape("green", "green",
          make_blob(green_c[1], green_c[2], 13, stretch = c(1, 1.1), phase = c(2, 0.3))),
    shape("cross_bunker_1", "bunker",
          make_blob(282, -3, 5, stretch = c(1.4, 1.3), phase = c(0.2, 1))),
    shape("cross_bunker_2", "bunker",
          make_blob(300, 10, 5, stretch = c(1.4, 1.2), phase = c(2.2, 0.4))),
    shape("left_greenside", "bunker",
          make_blob(374, 33, 5, stretch = c(1.7, 1), angle = 0.4)),
    shape("right_greenside", "bunker",
          make_blob(372, -4, 5, stretch = c(1.7, 1), angle = -0.4))
  )

  trees <- rbind(
    make_tree_line(seq(40, 410, by = 12), function(x) centre(x) + 33 + 3 * sin(x / 13)),
    make_tree_line(seq(40, 410, by = 12), function(x) centre(x) - 31 - 3 * sin(x / 9))
  )

  build_hole("Hole 2: The Bunkers", par = 4, pin = c(x = 386, y = 17),
             centre_fn = centre, shapes = shapes, trees = trees,
             bounds = list(x = c(-15, 415), y = c(-48, 68)),
             green_centre = green_c)
}


# Hole 3: a 555-yard par 5 with a creek crossing the fairway about 90 yards
# short of the green. Go for it in two, or lay up short of the creek?
make_hole_creek <- function() {
  centre <- function(x) ifelse(x < 300, 0, (x - 300)^2 / 4500)
  green_c <- c(552, 14)

  # The creek: a wiggly band crossing the hole from side to side.
  cy <- seq(-62, 72, length.out = 40)
  creek_x <- 462 + 4 * sin(cy / 9)
  creek <- data.frame(x = c(creek_x - 7, rev(creek_x + 7)), y = c(cy, rev(cy)))

  shapes <- rbind(
    shape("tee", "tee", data.frame(x = c(-7, 7, 7, -7), y = c(-5, -5, 5, 5))),
    shape("fairway", "fairway",
          make_fairway(220, 448, centre, function(x) 18 + 3 * sin(x / 40))),
    shape("approach", "fairway",
          make_fairway(478, 538, centre, function(x) 14)),
    shape("fringe", "fringe",
          make_blob(green_c[1], green_c[2], 17.5, stretch = c(1.1, 1), phase = c(1.2, 2.2))),
    shape("green", "green",
          make_blob(green_c[1], green_c[2], 15, stretch = c(1.1, 1), phase = c(1.2, 2.2))),
    shape("fw_bunker", "bunker",
          make_blob(330, -22, 6, stretch = c(2, 1), phase = c(0.4, 1.1))),
    shape("greenside_left", "bunker",
          make_blob(540, 36, 5, stretch = c(1.8, 1), angle = 0.3)),
    shape("greenside_right", "bunker",
          make_blob(548, -6, 5, stretch = c(1.6, 1), angle = -0.5)),
    shape("creek", "water", creek)
  )

  trees <- rbind(
    make_tree_line(seq(50, 590, by = 13), function(x) centre(x) + 40 + 4 * sin(x / 15)),
    make_tree_line(seq(50, 590, by = 13), function(x) centre(x) - 38 - 4 * sin(x / 12))
  )

  build_hole("Hole 3: The Creek", par = 5, pin = c(x = 557, y = 17),
             centre_fn = centre, shapes = shapes, trees = trees,
             bounds = list(x = c(-15, 595), y = c(-60, 72)),
             green_centre = green_c)
}


# Hole 4: a 162-yard par 3 over water. The pond guards the front and right
# of the green; a bunker sits long left. Which club, and do you aim away
# from the water?
make_hole_island <- function() {
  centre <- function(x) rep(0, length(x))
  green_c <- c(160, 2)

  pond <- make_blob(128, -10, 24, stretch = c(1, 1.5), phase = c(0.7, 2.4))
  shapes <- rbind(
    shape("tee", "tee", data.frame(x = c(-6, 6, 6, -6), y = c(-5, -5, 5, 5))),
    shape("fringe", "fringe",
          make_blob(green_c[1], green_c[2], 16, stretch = c(1, 1.2), phase = c(0.5, 1.7))),
    shape("green", "green",
          make_blob(green_c[1], green_c[2], 13.5, stretch = c(1, 1.2), phase = c(0.5, 1.7))),
    shape("long_left", "bunker",
          make_blob(178, 20, 5, stretch = c(1.6, 1), angle = 0.6)),
    shape("pond", "water", pond)
  )

  trees <- rbind(
    make_tree_line(seq(20, 200, by = 12), function(x) 42 + 3 * sin(x / 11)),
    make_tree_line(seq(20, 200, by = 12), function(x) -48 - 3 * sin(x / 8))
  )

  build_hole("Hole 4: The Island", par = 3, pin = c(x = 162, y = -4),
             centre_fn = centre, shapes = shapes, trees = trees,
             bounds = list(x = c(-12, 205), y = c(-55, 50)),
             green_centre = green_c)
}


# 4. Which surface is a ball on? ----------------------------------------------

# Is each point (px, py) inside the polygon? "Ray casting": draw a line from
# the point to the right and count polygon edges it crosses. Odd = inside.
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

in_trees <- function(x, y, trees) {
  hit <- rep(FALSE, length(x))
  for (i in seq_len(nrow(trees))) {
    hit <- hit | ((x - trees$x[i])^2 + (y - trees$y[i])^2 <= trees$r[i]^2)
  }
  hit
}

# Returns the lie for each ball: "tee", "fairway", "rough", "fringe", "green",
# "bunker", "trees", "water" or "OB" (out of bounds).
classify_lie <- function(x, y, hole) {
  lie <- rep("rough", length(x))
  decided <- rep(FALSE, length(x))

  for (surface in hole$priority) {
    if (surface == "trees") {
      hit <- !decided & in_trees(x, y, hole$trees)
      lie[hit] <- "trees"
      decided <- decided | hit
      next
    }
    for (shape_id in unique(hole$shapes$id[hole$shapes$type == surface])) {
      s <- hole$shapes[hole$shapes$id == shape_id, ]
      hit <- !decided & point_in_polygon(x, y, s$x, s$y)
      lie[hit] <- if (surface == "ob") "OB" else surface
      decided <- decided | hit
    }
  }

  out <- x < hole$bounds$x[1] | x > hole$bounds$x[2] |
    y < hole$bounds$y[1] | y > hole$bounds$y[2]
  lie[out] <- "OB"
  lie
}

yards_to_pin <- function(x, y, hole) {
  sqrt((x - hole$pin["x"])^2 + (y - hole$pin["y"])^2)
}


# 5. Expected strokes to finish (short game and the colour map) ---------------

# p carries the player's skill: putt_mult stretches the tour putting numbers
# (e.g. 1.15 = 15% more putts beyond the last one), grass_extra adds strokes
# from off the green (see grass_strokes), and lie_penalty is the extra cost
# of each lie.
strokes_to_finish <- function(x, y, lie, hole, p = default_params) {
  d <- unname(yards_to_pin(x, y, hole))
  out <- rep(NA_real_, length(x))
  putts <- function(feet) 1 + (putts_expected(feet) - 1) * p$putt_mult
  from_grass <- function(yards) grass_strokes(yards, p)

  on_green <- lie == "green"
  out[on_green] <- putts(d[on_green] * 3)               # yards -> feet
  fringe <- lie == "fringe"
  out[fringe] <- putts(d[fringe] * 3) + 0.08             # a bit harder than a putt
  other <- lie %in% c("tee", "fairway", "rough", "bunker", "trees")
  out[other] <- from_grass(d[other]) + p$lie_penalty[lie[other]]

  # Only for the colour map: water and OB spots.
  wet <- lie == "water"
  out[wet] <- 1 + from_grass(d[wet]) + p$lie_penalty[["rough"]]
  ob <- lie == "OB"
  out[ob] <- 1 + from_grass(hole$yards)
  out
}


# 6. Hitting shots ------------------------------------------------------------

# How far you can hit from each lie (yards). From trees you have to punch out.
max_reach <- c(tee = 260, fairway = 260, rough = 230, bunker = 190, trees = 140)

# Settings you can change in the app.
default_params <- list(
  # Misses are about 4.5% of the shot's length (1 standard deviation).
  # Calibrated so a simulated approach from the fairway averages about the
  # same as the tour baseline: e.g. 130 yds -> 2.90 (baseline 2.88),
  # 176 yds -> 3.05 (baseline 3.06).
  approach_scatter = 0.045,
  rough_mult  = 1.6,        # from the rough, misses are this many times bigger
  bunker_mult = 2.0,        # same for fairway bunkers
  trees_mult  = 2.5,        # same for punching out of trees
  putt_mult   = 1,          # tour-level putting
  grass_extra = 0,          # tour-level everywhere off the green
  lie_penalty = lie_penalty,
  max_reach   = max_reach,
  # Shot strategy (see choose_target):
  approach_target = 0,      # 0 = aim at the pin, 1 = aim at the middle of the green
  go_max      = Inf,        # go for the green from up to this many yards (if you can reach)
  layup_yards = 100         # otherwise lay up to leave this many yards
)

scatter_multiplier <- function(lie, p) {
  ifelse(lie == "rough", p$rough_mult,
  ifelse(lie == "bunker", p$bunker_mult,
  ifelse(lie == "trees", p$trees_mult, 1)))
}

# Where should each ball aim its next shot?
#   GO FOR THE GREEN if it's within reach and within go_max yards: aim
#   somewhere between the pin and the middle of the green (approach_target).
#   Otherwise LAY UP: aim at the spot on the middle of the hole that leaves
#   layup_yards to the pin, or as far toward it as you can hit.
# Returns the target point and how far the ball is meant to fly.
choose_target <- function(x, y, lie, hole, p) {
  reach <- p$max_reach[lie]
  reach[is.na(reach)] <- p$max_reach[["fairway"]]   # safety net for any other lie
  d_pin <- unname(yards_to_pin(x, y, hole))

  # Going for the green.
  gx <- hole$pin["x"] + p$approach_target * (hole$green_centre["x"] - hole$pin["x"])
  gy <- hole$pin["y"] + p$approach_target * (hole$green_centre["y"] - hole$pin["y"])
  # (Once you're within 30 yards of your lay-up distance, you go for it, so
  # a ball that finishes just past the lay-up spot doesn't lay up again.)
  go <- d_pin <= pmin(reach, pmax(p$go_max, p$layup_yards + 30))

  # Laying up: the point on the hole's centre line that leaves layup_yards.
  xs <- seq(hole$tee["x"], hole$pin["x"], by = 1)
  ys <- hole$centre_fn(xs)
  left <- sqrt((xs - hole$pin["x"])^2 + (ys - hole$pin["y"])^2)
  k <- which.min(abs(left - p$layup_yards))
  tx <- ifelse(go, gx, xs[k])
  ty <- ifelse(go, gy, ys[k])

  dist <- sqrt((tx - x)^2 + (ty - y)^2)
  list(tx = unname(tx), ty = unname(ty), dist = unname(dist),
       planned = unname(pmin(dist, reach)))
}

# One shot from each ball's position toward its target. If the target is
# out of reach, the ball goes as far as it can toward it.
hit_next_shot <- function(x, y, lie, hole, p) {
  n <- length(x)
  t <- choose_target(x, y, lie, hole, p)

  # Standard deviation of the miss grows with the length of the shot.
  sd <- p$approach_scatter * t$planned * scatter_multiplier(lie, p)
  along <- t$planned + rnorm(n, 0, sd * 1.3)   # long/short misses are a bit bigger
  side  <- rnorm(n, 0, sd)                      # left/right misses

  ux <- (t$tx - x) / t$dist   # unit vector pointing at the target
  uy <- (t$ty - y) / t$dist
  list(x = unname(x + ux * along - uy * side),
       y = unname(y + uy * along + ux * side))
}

# After going in the water: one penalty stroke, then drop.
#   1. Sideways (up to 40 yards toward the middle of the hole), like the
#      lateral relief you'd take beside a pond.
#   2. If there's no dry ground sideways (e.g. a creek that crosses the whole
#      fairway), go BACK on the line from the pin through the ball until
#      it's dry: "back-on-the-line" relief.
# Returns the new x and y.
drop_from_water <- function(x, y, hole) {
  bad <- function(px, py) classify_lie(px, py, hole) %in% c("water", "OB")
  new_x <- x; new_y <- y
  wet <- rep(TRUE, length(x))

  dirn <- sign(hole$centre_fn(x) - y)
  dirn[dirn == 0] <- 1
  for (k in 1:40) {
    cand <- y + dirn * k
    found <- wet & !bad(x, cand)
    new_y[found] <- cand[found] + dirn[found]   # one extra yard clear
    wet <- wet & !found
    if (!any(wet)) break
  }

  if (any(wet)) {
    away_x <- x - hole$pin["x"]; away_y <- y - hole$pin["y"]
    len <- sqrt(away_x^2 + away_y^2)
    ux <- unname(away_x / len); uy <- unname(away_y / len)
    for (k in 1:150) {
      cx <- x + ux * k; cy <- y + uy * k
      found <- wet & !bad(cx, cy)
      new_x[found] <- cx[found] + ux[found] * 2; new_y[found] <- cy[found] + uy[found] * 2
      wet <- wet & !found
      if (!any(wet)) break
    }
  }
  list(x = unname(new_x), y = unname(new_y))
}

# Play every ball from where it is until it's on/near the green.
# Returns the finished state for every ball.
play_out <- function(x, y, lie, strokes, hole, p, track = 0, max_shots = 6) {
  n <- length(x)
  first_green_strokes <- rep(NA_real_, n)
  proximity_ft <- rep(NA_real_, n)
  path <- list()

  # Balls already on the green (e.g. a drive on a short hole).
  g <- lie == "green"
  first_green_strokes[g] <- strokes[g]
  proximity_ft[g] <- yards_to_pin(x[g], y[g], hole) * 3

  for (shot in seq_len(max_shots)) {
    far <- yards_to_pin(x, y, hole) > SHORT_GAME_YARDS
    active <- which(!(lie %in% c("green", "fringe")) & far)
    if (length(active) == 0) break

    start_x <- x[active]; start_y <- y[active]; start_lie <- lie[active]
    new <- hit_next_shot(start_x, start_y, start_lie, hole, p)
    new_lie <- classify_lie(new$x, new$y, hole)
    strokes[active] <- strokes[active] + 1

    # Out of bounds: penalty stroke, play again from the same spot.
    ob <- new_lie == "OB"
    strokes[active[ob]] <- strokes[active[ob]] + 1
    new$x[ob] <- start_x[ob]; new$y[ob] <- start_y[ob]; new_lie[ob] <- start_lie[ob]

    # Water: penalty stroke, drop beside the water.
    wet <- new_lie == "water"
    if (any(wet)) {
      strokes[active[wet]] <- strokes[active[wet]] + 1
      drop <- drop_from_water(new$x[wet], new$y[wet], hole)
      new$x[wet] <- drop$x; new$y[wet] <- drop$y
      new_lie[wet] <- classify_lie(new$x[wet], new$y[wet], hole)
    }

    x[active] <- new$x; y[active] <- new$y; lie[active] <- new_lie

    # First time reaching the green: remember strokes taken and how close.
    reached <- active[new_lie == "green" & is.na(first_green_strokes[active])]
    first_green_strokes[reached] <- strokes[reached]
    proximity_ft[reached] <- yards_to_pin(x[reached], y[reached], hole) * 3

    tracked <- active[active <= track]
    if (length(tracked) > 0) {
      path[[length(path) + 1]] <- data.frame(ball = tracked, x = x[tracked], y = y[tracked])
    }
  }

  list(x = x, y = y, lie = lie,
       score = strokes + strokes_to_finish(x, y, lie, hole, p),
       first_green_strokes = first_green_strokes,
       proximity_ft = proximity_ft,
       path = do.call(rbind, path))
}

# The full hole for one club: tee shot, then play_out().
simulate_hole <- function(club_name, distance, sd_distance, sd_side, hole,
                          n = 1000, aim = 0, p = default_params, track = 25) {
  # Tee shot. Nobody plans to fly the ball past the pin: on a par 3 (or a
  # drivable par 4) you swing easier, so the planned distance is capped at
  # the distance to the pin. The club's scatter stays the same.
  distance <- min(distance, unname(yards_to_pin(hole$tee["x"], hole$tee["y"], hole)))
  x <- rnorm(n, hole$tee["x"] + distance, sd_distance)
  y <- rnorm(n, hole$tee["y"] + aim, sd_side)
  lie <- classify_lie(x, y, hole)
  strokes <- rep(1, n)

  # Out of bounds off the tee: penalty stroke and hit again (up to 3 tries).
  for (attempt in 1:3) {
    ob <- which(lie == "OB")
    if (length(ob) == 0) break
    strokes[ob] <- strokes[ob] + 2   # 1 penalty + the new tee shot
    x[ob] <- rnorm(length(ob), hole$tee["x"] + distance, sd_distance)
    y[ob] <- rnorm(length(ob), hole$tee["y"] + aim, sd_side)
    lie[ob] <- classify_lie(x[ob], y[ob], hole)
  }
  # Still OB after 3 tries (very rare): play the next shot from the tee.
  still_ob <- lie == "OB"
  x[still_ob] <- hole$tee["x"]; y[still_ob] <- hole$tee["y"]; lie[still_ob] <- "tee"

  tee_lie <- lie   # where the tee shot finished (before any water drop)
  tee_lie[still_ob] <- "OB"

  wet <- lie == "water"
  if (any(wet)) {
    strokes[wet] <- strokes[wet] + 1
    drop <- drop_from_water(x[wet], y[wet], hole)
    x[wet] <- drop$x; y[wet] <- drop$y
    lie[wet] <- classify_lie(x[wet], y[wet], hole)
  }

  tee_x <- x; tee_y <- y
  approach_yards <- unname(yards_to_pin(x, y, hole))

  result <- play_out(x, y, lie, strokes, hole, p, track = track)

  shots <- data.frame(
    club = club_name,
    tee_x = unname(tee_x), tee_y = unname(tee_y), tee_lie = tee_lie,
    approach_yards = approach_yards,
    score = result$score,
    gir = !is.na(result$first_green_strokes) &
      result$first_green_strokes <= hole$par - 2,
    proximity_ft = result$proximity_ft
  )

  # Paths for drawing: tee -> tee-shot landing -> each later shot.
  ids <- seq_len(min(track, n))
  if (length(ids) == 0) return(shots)   # no paths wanted
  start <- data.frame(ball = ids, x = unname(hole$tee["x"]), y = unname(hole$tee["y"]), step = 0)
  first <- data.frame(ball = ids, x = tee_x[ids], y = tee_y[ids], step = 1)
  later <- result$path
  if (!is.null(later)) later$step <- 1 + ave(later$ball, later$ball, FUN = seq_along)
  paths <- rbind(start, first, later)
  paths$club <- club_name
  attr(shots, "paths") <- paths[order(paths$ball, paths$step), ]
  shots
}

# One summary row per club.
summarise_shots <- function(shots) {
  rows <- lapply(split(shots, shots$club), function(d) {
    in_play <- !(d$tee_lie %in% c("water", "OB"))
    trouble <- d$tee_lie %in% c("bunker", "trees", "water", "OB")
    data.frame(
      Club = d$club[1],
      `Expected score` = sprintf("%.2f", mean(d$score)),
      `Approach left (yds)` = round(mean(d$approach_yards[in_play])),
      `Fairway hit %` = round(100 * mean(d$tee_lie == "fairway")),
      `Green in regulation %` = round(100 * mean(d$gir)),
      `Proximity on green (ft)` = round(mean(d$proximity_ft[d$gir])),
      `Trouble off tee %` = round(100 * mean(trouble)),
      check.names = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out[order(out$`Expected score`), ]
}


# 7. Pictures -----------------------------------------------------------------

lie_colours <- c(
  OB      = "#2b5222",
  rough   = "#4b8a35",
  fairway = "#a2e276",  fairway_stripe = "#92d667",
  tee     = "#a2e276",
  fringe  = "#b2ea88",
  green   = "#cdf5ad",
  bunker  = "#f1e4bd",
  water   = "#4a8fc7",
  trees   = "#2c5a22"
)

# Colour every square yard of the hole, once, into an image.
hole_raster <- function(hole) {
  b <- hole$bounds
  xs <- seq(b$x[1] + 0.5, b$x[2] - 0.5, by = 1)
  ys <- seq(b$y[2] - 0.5, b$y[1] + 0.5, by = -1)   # top row first
  grid <- expand.grid(x = xs, y = ys)
  lie <- classify_lie(grid$x, grid$y, hole)

  col <- lie_colours[lie]
  # Mowing stripes on the fairway and tee, every 10 yards.
  stripe <- lie %in% c("fairway", "tee") & (floor(grid$x / 10) %% 2 == 0)
  col[stripe] <- lie_colours[["fairway_stripe"]]
  matrix(col, nrow = length(ys), byrow = TRUE)
}

# Expected strokes from every spot (for the colour map).
strokes_grid <- function(hole, p = default_params, step = 2) {
  grid <- expand.grid(
    x = seq(hole$bounds$x[1], hole$bounds$x[2], by = step),
    y = seq(hole$bounds$y[1], hole$bounds$y[2], by = step)
  )
  grid$lie <- classify_lie(grid$x, grid$y, hole)
  grid$strokes <- strokes_to_finish(grid$x, grid$y, grid$lie, hole, p)
  grid
}


# 8. Finding the best strategy ------------------------------------------------

# A bag of tee-shot clubs: average distance, and scatter (sd) in yards.
# Shorter clubs go less far but scatter less, so they're more accurate.
default_bag <- data.frame(
  club        = c("Driver", "3 wood", "Hybrid", "5 iron", "7 iron"),
  distance    = c(285,      255,      230,      200,      175),
  sd_distance = c(12,       10,       9,        8,        7),
  sd_side     = c(16,       11,       9,        7,        6)
)

# Try every club in the bag at every aim point and record the average score.
# set.seed() before each run gives every option the SAME random "swings"
# ("common random numbers"), so differences come from the strategy, not luck.
find_best_strategy <- function(hole, bag = default_bag, aims = seq(-30, 30, by = 5),
                               n = 500, p = default_params, progress = NULL) {
  results <- list()
  total <- nrow(bag) * length(aims)
  for (i in seq_len(nrow(bag))) {
    for (aim in aims) {
      set.seed(2024)
      s <- simulate_hole(bag$club[i], bag$distance[i], bag$sd_distance[i],
                         bag$sd_side[i], hole, n = n, aim = aim, p = p, track = 0)
      in_play <- !(s$tee_lie %in% c("water", "OB"))
      results[[length(results) + 1]] <- data.frame(
        club = bag$club[i], aim = aim,
        expected_score = mean(s$score),
        approach_yards = mean(s$approach_yards[in_play]),
        fairway_pct = 100 * mean(s$tee_lie == "fairway")
      )
      if (!is.null(progress)) progress(1 / total)
    }
  }
  out <- do.call(rbind, results)
  out$club <- factor(out$club, levels = bag$club)
  out
}

# The best aim for each club, best club first.
best_per_club <- function(results) {
  best <- do.call(rbind, lapply(split(results, results$club), function(d) d[which.min(d$expected_score), ]))
  best[order(best$expected_score), ]
}

# After picking the tee shot, try different plans for the shots that follow:
# where to aim approaches, when to go for the green, and where to lay up.
plan_options <- expand.grid(
  approach_target = c(0, 0.5, 1),
  go_max          = c(Inf, 200, 170, 0),
  layup_yards     = c(100, 70, 120)
)

describe_plan <- function(approach_target, go_max, layup_yards) {
  aim <- c("0" = "aim at the pin", "0.5" = "aim between the pin and the middle",
           "1" = "aim at the middle of the green")[as.character(approach_target)]
  go <- ifelse(is.infinite(go_max), "go for the green whenever you can reach it",
        ifelse(go_max == 0, "always lay up on long shots",
               sprintf("go for the green from %.0f yards or closer", go_max)))
  sprintf("%s; %s; lay up to %.0f yards", aim, go, layup_yards)
}

find_best_plan <- function(hole, club, aim, n = 500, p = default_params, progress = NULL) {
  rows <- lapply(seq_len(nrow(plan_options)), function(i) {
    pp <- p
    pp$approach_target <- plan_options$approach_target[i]
    pp$go_max          <- plan_options$go_max[i]
    pp$layup_yards     <- plan_options$layup_yards[i]
    set.seed(2024)
    s <- simulate_hole(club$club, club$distance, club$sd_distance, club$sd_side,
                       hole, n = n, aim = aim, p = pp, track = 0)
    if (!is.null(progress)) progress(1 / nrow(plan_options))
    cbind(plan_options[i, ], expected_score = mean(s$score))
  })
  out <- do.call(rbind, rows)
  out$plan <- describe_plan(out$approach_target, out$go_max, out$layup_yards)
  # Several plans can give identical results (e.g. lay-up settings on a
  # short par 4 where you never lay up): keep the first, simplest one.
  out <- out[!duplicated(round(out$expected_score, 6)), ]
  out[order(out$expected_score), ]
}

# All the built-in holes, in order.
builtin_holes <- function() {
  list(make_hole_pond(), make_hole_bunkers(), make_hole_creek(), make_hole_island())
}
