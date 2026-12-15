# Generates the MADE-UP example rounds in examples/rounds/ for a roughly
# 15-handicap golfer, so the My stats tab has something to show.
# Run from the project folder: Rscript examples/make_example_rounds.R
source("R/hole_model.R"); source("R/player.R"); source("R/rounds.R")
pars  <- c(4,4,3,5,4,4,3,4,5, 4,3,4,5,4,4,3,4,5)
yards <- c(385,410,165,515,360,425,185,395,530, 370,150,415,500,345,430,175,405,540)
pick <- function(probs) sample(names(probs), 1, prob = probs)

play_hole <- function(par, len) {
  toks <- character(0); d <- len; lie <- "T"
  for (guard in 1:15) {
    start <- d; start_lie <- lie; pen <- ""; holed <- FALSE
    if (lie == "G") {
      if (runif(1) < 1 / (1 + (d / 7.5)^2.2)) holed <- TRUE
      else d <- max(1, abs(if (d > 20) rnorm(1, d * 0.12 + 2, 1.5) else rnorm(1, d * 0.15 + 1.2, 0.8)))
      new <- "G"
    } else if (lie == "T" && par >= 4) {
      d <- abs(d - rnorm(1, 235, 18))
      new <- pick(c(F = .5, R = .33, S = .07, X = .06, P = .04))
      if (new == "P") { pen <- "P"; new <- "R" }
    } else if (d > 30) {
      if (d > 215) { d <- abs(d - rnorm(1, 190, 20)); new <- pick(c(F = .55, R = .35, X = .1)) }
      else {
        adj <- c(T = 0, F = 0, R = .15, S = .22, X = .3)[[lie]]
        if (runif(1) < max(.08, .85 - (d - 80) * .004 - adj)) { new <- "G"; d <- max(3, rgamma(1, 2.2, 2.2 / (d * 0.28))) }
        else { new <- pick(c(R = .6, S = .3, F = .1)); d <- runif(1, 6, 28) }
      }
    } else {
      if (lie == "S" && runif(1) < .15) { new <- "S"; d <- runif(1, 5, 12) }
      else if (runif(1) < .03) holed <- TRUE
      else { new <- "G"; d <- max(2, rgamma(1, 2, 2 / (if (lie == "S") 14 else 9))) }
    }
    toks <- c(toks, sprintf("%s%d%s", start_lie, max(1, round(start)), pen))
    if (holed) break
    lie <- new
  }
  toks
}

dir.create(EXAMPLES_DIR, recursive = TRUE, showWarnings = FALSE)
unlink(list.files(EXAMPLES_DIR, full.names = TRUE))
ROUNDS_DIR <- EXAMPLES_DIR
dates <- as.Date(c("2026-09-06", "2026-09-20", "2026-10-04", "2026-10-18", "2026-11-01"))
for (i in seq_along(dates)) {
  set.seed(100 + i)
  text <- paste(sapply(1:18, function(h) sprintf("%d par%d: %s", h, pars[h], paste(play_hole(pars[h], yards[h]), collapse = " "))), collapse = "\n")
  r <- parse_round_text(text)
  stopifnot(length(r$errors) == 0)
  path <- save_round(r$shots, dates[i], "Example Course")
  cat(path, "score", sum(hole_scores(r$shots)$score), "\n")
  if (i == 1) cat(paste(head(strsplit(text, "\n")[[1]], 4), collapse = "\n"), "\n")
}
s <- load_rounds(include_examples = TRUE)
for (lv in c("Tour pro", "Scratch", "10 handicap", "20 handicap")) {
  sg <- add_strokes_gained(s, benchmark_params(lv))
  rs <- round_summary(sg, rounds_index(s))
  cat("\nvs", lv, ": mean SG by category\n"); print(round(colMeans(rs[, c(CATEGORIES, "Total")]), 2))
}
