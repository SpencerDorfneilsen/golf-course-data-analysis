# player.R
# -----------------------------------------------------------------------------
# Players: skill levels, golf bags, and saved player profiles.
#
# The rest of the simulator started out assuming a TOUR PRO. This file lets
# it simulate YOU instead:
#   - SKILL LEVEL changes how accurate approach shots are, and how many
#     strokes the short game and putting take.
#   - THE BAG says how far each of your clubs goes and how much it scatters.
#
# Amateur numbers here are ROUGH ESTIMATES, scaled from the tour baselines to
# land near published amateur averages (e.g. a 10 handicap needing ~3.3
# strokes from 150 yards in the fairway, versus ~3.0 for a tour pro).
# They're a starting point: adjust your own bag to match your game.
# -----------------------------------------------------------------------------

PROFILES_DIR <- "profiles"

# One row per skill level.
#   approach_scatter: approach misses as a share of the shot's length (1 sd)
#   putt_mult: stretches the tour putting numbers
#   grass_extra: extra strokes vs a tour pro from 450 yards (less when closer;
#     see grass_strokes() in hole_model.R)
#   *_pen: extra strokes from the rough, bunkers and trees (short game)
skill_levels <- data.frame(
  level            = c("Tour pro", "Scratch", "10 handicap", "20 handicap", "30 handicap"),
  approach_scatter = c(0.045,      0.055,     0.070,         0.090,         0.110),
  putt_mult        = c(1.00,       1.06,      1.15,          1.25,          1.35),
  grass_extra      = c(0.00,       0.25,      0.85,          1.50,          2.10),
  rough_pen        = c(0.25,       0.28,      0.32,          0.38,          0.45),
  bunker_pen       = c(0.35,       0.40,      0.50,          0.65,          0.80),
  trees_pen        = c(0.60,       0.65,      0.75,          0.85,          1.00)
)

CLUBS <- c("Driver", "3 wood", "Hybrid", "5 iron", "7 iron", "9 iron")

# A typical bag for each skill level: average distance (yards), long/short
# scatter and left/right scatter (yards, 1 sd: about 2 in 3 shots land
# within this distance of the target).
preset_bag <- function(level) {
  presets <- list(
    "Tour pro"    = list(d = c(285, 255, 230, 200, 175, 150), sl = c(12, 10, 9, 8, 7, 6),     ss = c(16, 11, 9, 7, 6, 5)),
    "Scratch"     = list(d = c(265, 240, 215, 190, 165, 140), sl = c(14, 12, 10, 9, 8, 7),    ss = c(18, 14, 11, 9, 8, 6)),
    "10 handicap" = list(d = c(240, 220, 195, 175, 150, 125), sl = c(18, 15, 13, 12, 10, 8),  ss = c(22, 17, 14, 12, 10, 8)),
    "20 handicap" = list(d = c(220, 200, 180, 160, 135, 110), sl = c(22, 18, 16, 14, 12, 10), ss = c(27, 21, 17, 15, 12, 10)),
    "30 handicap" = list(d = c(200, 180, 160, 140, 120, 95),  sl = c(25, 22, 19, 17, 14, 12), ss = c(32, 25, 20, 18, 14, 12))
  )
  b <- presets[[level]]
  data.frame(club = CLUBS, in_bag = TRUE, distance = b$d,
             sd_distance = b$sl, sd_side = b$ss)
}

new_player <- function(name, level) {
  list(name = name, level = level, bag = preset_bag(level))
}

# Turn a player into the settings the simulator uses.
player_params <- function(player, rough_mult = 1.6, bunker_mult = 2.0) {
  s <- skill_levels[skill_levels$level == player$level, ]
  p <- default_params
  p$approach_scatter <- s$approach_scatter
  p$putt_mult  <- s$putt_mult
  p$grass_extra <- s$grass_extra
  p$rough_mult <- rough_mult
  p$bunker_mult <- bunker_mult
  p$lie_penalty <- c(tee = 0, fairway = 0, fringe = 0, rough = s$rough_pen,
                     bunker = s$bunker_pen, trees = s$trees_pen)

  # How far you can go with an approach: your longest club that isn't the
  # driver from the fairway, a bit less from the rough and bunkers.
  bag <- player$bag[player$bag$in_bag, ]
  long <- max(c(bag$distance[bag$club != "Driver"], 150))
  p$max_reach <- c(tee = long, fairway = long, rough = round(long * 0.88),
                   bunker = round(long * 0.75), trees = 120)
  p
}

# The clubs actually in the bag, in the format the simulator uses.
player_bag <- function(player) {
  b <- player$bag[player$bag$in_bag, c("club", "distance", "sd_distance", "sd_side")]
  rownames(b) <- NULL
  b
}

# Save and load ----------------------------------------------------------------

profile_file_name <- function(name) {
  slug <- tolower(gsub("[^A-Za-z0-9]+", "-", name))
  file.path(PROFILES_DIR, paste0(gsub("^-|-$", "", slug), ".json"))
}

save_player <- function(player) {
  dir.create(PROFILES_DIR, showWarnings = FALSE)
  path <- profile_file_name(player$name)
  jsonlite::write_json(player, path, auto_unbox = TRUE, pretty = TRUE)
  path
}

load_players <- function() {
  examples <- list(new_player("Tour pro (example)", "Tour pro"),
                   new_player("10 handicap (example)", "10 handicap"))
  files <- list.files(PROFILES_DIR, pattern = "\\.json$", full.names = TRUE)
  saved <- lapply(files, function(f) {
    tryCatch({
      pl <- jsonlite::read_json(f, simplifyVector = TRUE)
      pl$bag <- as.data.frame(pl$bag)
      pl
    }, error = function(e) { message("Couldn't load ", f, ": ", conditionMessage(e)); NULL })
  })
  players <- c(examples, Filter(Negate(is.null), saved))
  setNames(players, vapply(players, function(p) p$name, ""))
}
