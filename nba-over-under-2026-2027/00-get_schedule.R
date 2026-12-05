library(rvest)
library(tidyverse)

# Season constants (season_label, ending_season_year, nba_cup_champ_date, ...)
if (!exists("season_path")) {
  source(if (file.exists("00-season-config.R")) "00-season-config.R" else
    file.path("nba-over-under-2026-2027", "00-season-config.R"))
}

# https://www.basketball-reference.com/leagues/NBA_2027_games-october.html
base_url <- paste0("https://www.basketball-reference.com/leagues/NBA_",
                   ending_season_year, "_games-")
months <- c("october", "november", "december", "january", "february", "march",
            "april")

scrape_month <- function(month) {
  url <- paste0(base_url, month, ".html")
  page <- read_html(url)

  table_raw <- page %>%
    html_table(header = TRUE) %>%
    .[[1]]  # The schedule is the first table on the page

  # Rename every column so the duplicate "PTS" and blank headers become unique
  table <- table_raw %>%
    rename(
      game_date = Date,
      start_time = `Start (ET)`,
      away_team = `Visitor/Neutral`,
      visitor_pts = 4,
      home_team = `Home/Neutral`,
      home_pts = 6,
      box_score = 7,
      overtime = 8,
      attendance = Attend.,
      game_duration = LOG,
      arena = Arena,
      notes = 12
    )

  message("Scraping schedule for month of ", str_to_sentence(month))
  Sys.sleep(3)

  table |> select(game_date, start_time, away_team, home_team)
}

# Scrape basketball-reference and write the schedule CSV.
#
# Until NBA Cup Group Play ends, basketball-reference lists 80 games per team
# (the last two per team depend on Group Play), and this writes the initial
# schedule. Once any Cup-dependent game is listed it writes the after-Cup
# file instead, even while some teams are still short of 82 (on December 4,
# 2026 the eight quarterfinalists had 81 until their next game was set).
# Home/away splits are not checked: Cup knockout hosts get an extra home game
# (2025-26 had OKC and ORL at 42 home, NYK and SAS at 40).
#
# Returns TRUE when the complete (82 games a team) schedule was written.
get_nba_schedule <- function() {
  nba_schedule_raw <- map_dfr(months, scrape_month)

  nba_schedule <- nba_schedule_raw %>%
    filter(game_date != "Date") %>%  # repeated header rows
    mutate(
      game_date = as.Date(game_date, format = "%a, %b %d, %Y"),
      start_time = as.character(start_time)
    ) |>
    # The April page also lists play-in and playoff games once they are set
    filter(!is.na(game_date),
           game_date <= as.Date(nba_season_end_date)) |>
    # The NBA Cup championship does not count toward the regular season
    filter(game_date != as.Date(nba_cup_champ_date))

  games_per_team <- tibble(team = c(nba_schedule$home_team,
                                    nba_schedule$away_team)) |>
    count(team)

  message("Scraped ", nrow(nba_schedule), " regular-season games ",
          "(a complete season is 1230).")

  # A scrape that lost a page or a team must not replace a good schedule
  if (nrow(games_per_team) != 30 || any(games_per_team$n < 80)) {
    message("The scraped schedule is short (", nrow(games_per_team),
            " teams, fewest games ", min(games_per_team$n),
            "). Keeping the existing schedule; rerun later.")
    return(invisible(FALSE))
  }

  # The Cup final does not count toward the regular season and is dropped by
  # its date above. A team past 82 means it slipped through (a wrong
  # nba_cup_champ_date, most likely), so keep the old file and say so.
  over <- games_per_team |> filter(n > 82)
  if (nrow(over)) {
    warning("Teams with more than 82 games: ",
            paste0(over$team, " (", over$n, ")", collapse = ", "),
            ". Is the NBA Cup final on ", nba_cup_champ_date, "? Keeping ",
            "the existing schedule.")
    return(invisible(FALSE))
  }

  if (schedule_is_complete(nba_schedule)) {
    write_csv(nba_schedule, season_path(schedule_after_cup_file))
    message("Wrote ", schedule_after_cup_file, " (complete, 82 games a team)")
    return(invisible(TRUE))
  }

  if (any(games_per_team$n > 80)) {
    # The Cup knockout games and the games for teams out of the knockout
    # appear soon after Group Play ends, well before the final. Save them
    # now so the page lists them; later runs fill in the rest.
    write_csv(nba_schedule, season_path(schedule_after_cup_file))
    message("Wrote ", schedule_after_cup_file, " (partial: ",
            sum(games_per_team$n < 82), " teams below 82 games until the ",
            "Cup results set their last games)")
  } else {
    write_csv(nba_schedule, season_path(schedule_initial_file))
    message("Wrote ", schedule_initial_file, " (no Cup-dependent games yet)")
  }
  invisible(FALSE)
}

# Run when called as a script (Rscript 00-get_schedule.R or source()),
# but not when 02c-get-game-scores.R loads it just for the function.
if (!exists("load_schedule_function_only") || !load_schedule_function_only) {
  get_nba_schedule()
}
