# Runs every test in tests/testthat. From the project folder:
#   Rscript tests/run_tests.R
library(testthat)
source("R/hole_model.R")
source("R/player.R")
source("R/rounds.R"); source("R/draw_hole.R"); source("R/course.R")
test_dir("tests/testthat", reporter = "summary")
