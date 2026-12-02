# Saves the numbers behind one group update (the Updates tab of the season
# page) so the tab keeps showing them as they stood that day, after later
# games and any change to the chance model.
#
# Run from this folder once the day's build has the date in it:
#   Rscript 12-save-update-snapshot.R 2026-12-01
# It writes updates/<date>/{standings,chances,picks,points}.csv. The tab
# itself (make_plots.Rmd, with 12-update-graphics.R) reads only those files.

suppressPackageStartupMessages({
  library(httr); library(jsonlite); library(tidyverse); library(magrittr)
  library(curl); library(memoise); library(furrr); library(future)
  library(glue); library(stringi); library(rvest); library(ouanalytics)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) stop("usage: Rscript 12-save-update-snapshot.R YYYY-MM-DD")
as_of <- as.Date(args[1])

purrr::walk(list.files("nbastatR-r-files", full.names = TRUE), source)
source("00-season-config.R")
source("01-picks-formatting.R")
source("02c-get-game-scores.R")
source("03-data-wrangling.R")

if (!as_of %in% projected_score$Date) stop("no standings for ", as_of)
out <- file.path("updates", as_of)
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Every date up to the update, with the page's tiebreak order
projected_score |>
  filter(Date <= as_of) |>
  write_csv(file.path(out, "points.csv"))

projected_score |>
  filter(Date == as_of) |>
  write_csv(file.path(out, "standings.csv"))

# Chance to win from the cache the page builds (rds/chance_cache.rds)
readRDS("rds/chance_cache.rds")$results |>
  filter(date == as_of) |>
  select(date, player, p_first, p_top4, exp_place) |>
  write_csv(file.path(out, "chances.csv"))

# Each pick with the team's record and Over/Under pace that day
status <- player_projections_by_team |>
  ungroup() |>
  filter(Date == as_of) |>
  distinct(team = Team, record = `Current Record`,
           pace = `Current Over/Under`, vs_line = `Win % - Vegas`)
picks |>
  left_join(status, by = "team") |>
  write_csv(file.path(out, "picks.csv"))

# Team chances and each team's effect on the race, from the page's own
# simulation run again for this date. It reads a copy of the cache, so the
# page's cache file is left as it was.
source("09-season-graphics.R")
cache_copy <- tempfile(fileext = ".rds")
file.copy("rds/chance_cache.rds", cache_copy)
center <- chance_prior_center(
  projections, season_label, chance_center_weight,
  file.path("..", "nba-over-under-META", "preseason_projections.csv"))
season_schedule <- read_csv(current_schedule_file(), show_col_types = FALSE) |>
  transmute(date = as.Date(game_date), home = home_team, away = away_team)
sims <- chance_by_date(standings_grid, projections, picks, cache = cache_copy,
                       center = center, schedule = season_schedule,
                       detail_date = as_of)
detail <- attr(sims, "detail")
# The rerun must give the chances the page showed that day
check <- sims |> filter(date == as_of) |>
  inner_join(read_csv(file.path(out, "chances.csv"), show_col_types = FALSE),
             by = c("date", "player"))
stopifnot(nrow(check) == n_distinct(picks$player),
          isTRUE(all.equal(check$p_first.x, check$p_first.y, tolerance = 1e-9)))
detail$teams |>
  left_join(status, by = "team") |>
  write_csv(file.path(out, "team_chances.csv"))
write_csv(detail$swing, file.path(out, "team_swing.csv"))

message("wrote ", out)
