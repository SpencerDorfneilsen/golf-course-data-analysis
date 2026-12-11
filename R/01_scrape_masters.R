# 01_scrape_masters.R
# -----------------------------------------------------------------------------
# What this script does:
#   1. Downloads Wikipedia's "List of Masters Tournament champions" page
#   2. Pulls out the table of champions (year, winner, score, ...)
#   3. Cleans it up (removes footnote marks, turns text into numbers)
#   4. Saves it as a CSV file in the data/ folder
#
# Why Wikipedia? Its content is free to reuse (CC BY-SA license).
# The PGA Tour website's terms of use forbid scraping, so we don't use it.
#
# How to run: open this file in RStudio and click "Source" (top right of
# the editor), or press Cmd + Shift + S.
# -----------------------------------------------------------------------------

# Load the packages (toolboxes) we need.
library(rvest)   # reads web pages
library(dplyr)   # cleans and reshapes data
library(readr)   # reads and writes CSV files

# The web page we want.
url <- "https://en.wikipedia.org/wiki/List_of_Masters_Tournament_champions"

# Step 1: download the page.
page <- read_html(url)

# Step 2: grab every table on the page. html_table() returns a list of tables.
all_tables <- html_table(page)

# The champions table is the one with a "Champion" column.
# This is safer than saying "the 2nd table", because the page layout can change.
champions_raw <- NULL
for (tbl in all_tables) {
  if ("Champion" %in% names(tbl)) {
    champions_raw <- tbl
    break
  }
}
if (is.null(champions_raw)) stop("Couldn't find the champions table. The page may have changed.")

# The "To par" column has a very messy name (it includes hidden web styling),
# so we rename columns by position: Year, Country, Champion, Total score, To par, Notes.
names(champions_raw)[1:5] <- c("year", "country", "champion", "total_score", "to_par")

# Step 3: clean it.
masters <- champions_raw |>
  select(year, country, champion, total_score, to_par) |>
  # Drop years with no tournament (1943-1945, during World War II).
  filter(!grepl("^None", champion)) |>
  mutate(
    # A "†" next to the name means the tournament was decided in a playoff.
    playoff = grepl("†", champion),

    # Remove footnotes like "[12]", the † symbol, and win counts like "(2/6)".
    champion = gsub("\\[.*?\\]", "", champion),
    champion = gsub("[†‡]", "", champion),
    champion = gsub("\\(.*?\\)", "", champion),
    champion = trimws(champion),

    # Turn the score into a number (remove anything that isn't a digit).
    total_score = as.numeric(gsub("[^0-9]", "", total_score)),

    # "To par" uses special dash characters (− or –) instead of a normal
    # minus sign, and "E" for even par. Swap them for a normal "-".
    to_par = gsub("[−–]", "-", to_par),
    to_par = gsub("\\[.*?\\]", "", to_par),
    to_par = ifelse(trimws(to_par) == "E", "0", to_par),
    to_par = as.numeric(to_par),

    year = as.integer(year)
  ) |>
  filter(!is.na(year)) |>
  arrange(year)

# Take a quick look in the Console.
print(head(masters))
print(tail(masters))
cat("Rows:", nrow(masters), "\n")

# Step 4: save it.
write_csv(masters, "data/masters_champions.csv")
cat("Saved to data/masters_champions.csv\n")
