# Tables and charts for the Updates tab of the season page (make_plots.Rmd).
# Each reads only a snapshot folder written by 12-save-update-snapshot.R, so
# an update shows the numbers as they stood on its date.
# Sourced after 09-season-graphics.R (ou_col, theme_ou, player_colors, and
# ou_plotly come from there).

# A chance as a whole percent; under 1% (or over 99%) says so, not 0% or 100%
update_pct <- function(p) {
  case_when(p < 0.005 ~ "<1%", p > 0.995 ~ ">99%",
            TRUE ~ sprintf("%.0f%%", 100 * p))
}

update_nickname <- function(team) {
  str_remove(team, "^(Los Angeles|New York|New Orleans|Oklahoma City|San Antonio|Golden State|Portland|[A-Za-z]+) ")
}

read_update <- function(dir) {
  list(
    points = read_csv(file.path(dir, "points.csv"), show_col_types = FALSE),
    standings = read_csv(file.path(dir, "standings.csv"), show_col_types = FALSE),
    chances = read_csv(file.path(dir, "chances.csv"), show_col_types = FALSE),
    picks = read_csv(file.path(dir, "picks.csv"), show_col_types = FALSE)
  )
}

update_rank <- function(standings) {
  standings |>
    arrange(desc(`Projected Total Points`), desc(`Number Correct`),
            desc(`Number (Wage 15) Correct`), desc(`Number (Wage 14) Correct`),
            desc(`Number (Wage 13) Correct`), desc(`Number (Wage 12) Correct`)) |>
    mutate(Rank = row_number())
}

# Standings that day with that day's chance to win, one row per player
update_standings_table <- function(u, id) {
  shown <- update_rank(u$standings) |>
    left_join(u$chances, by = c("Player" = "player")) |>
    transmute(Rank, Player,
              `Projected points` = `Projected Total Points`,
              `Picks correct` = `Number Correct`,
              `Chance to finish first` = update_pct(p_first),
              `Chance to make the top 4` = update_pct(p_top4))
  css <- tags$style(HTML(sprintf(
    "#%s table.dataTable tbody tr:nth-child(4) td { border-bottom: 3px solid %s !important; }",
    id, ou_col$ink)))
  tagList(css, DT::datatable(
    shown, rownames = FALSE, elementId = id,
    options = list(dom = "t", pageLength = nrow(shown), ordering = FALSE,
                   columnDefs = list(list(className = "dt-right", targets = 2:5)))))
}

# Projected points for every player, from opening night to the update
update_points_chart <- function(u, title) {
  order <- update_rank(u$standings)$Player
  p <- u$points |>
    mutate(Player = factor(Player, levels = order)) |>
    ggplot(aes(x = Date, y = `Projected Total Points`, color = Player)) +
    geom_hline(yintercept = 0, color = ou_col$ink, linewidth = 0.3) +
    geom_line(linewidth = 0.6) +
    labs(x = NULL, y = NULL) +
    scale_color_manual(values = player_colors(order)) +
    theme_ou()
  ggplotly(p, tooltip = c("Date", "Projected Total Points", "Player")) |>
    layout(margin = list(t = 50),
           title = list(text = title, font = list(size = 18), x = 0,
                        xanchor = "left"),
           legend = list(orientation = "h", x = 0, xanchor = "left", y = -0.08,
                         yanchor = "top", title = list(text = ""))) |>
    ou_plotly()
}

# How far each pick sits from the group's average pick on that team, with
# Over as + and Under as -. Distance 0 means everyone picked alike.
update_differentiating <- function(u, n = 5) {
  u$picks |>
    mutate(signed = if_else(choice == "OVER", wage, -wage)) |>
    group_by(team) |>
    mutate(distance = abs(signed - mean(signed))) |>
    ungroup() |>
    group_by(player) |>
    slice_max(distance, n = n, with_ties = FALSE) |>
    ungroup() |>
    mutate(right = choice == pace,
           nickname = update_nickname(team),
           label = sprintf("%s: %d %s", nickname, wage, str_to_title(choice)))
}

# One small bar chart per player, in standings order. The pick is in the
# row label, never on the bar; dark = on the right side of the line that
# day, light = on the wrong side.
update_differentiating_charts <- function(u) {
  d <- update_differentiating(u)
  ranked <- update_rank(u$standings)
  x_max <- ceiling(max(d$distance) / 5) * 5
  charts <- lapply(seq_len(nrow(ranked)), function(i) {
    who <- ranked$Player[i]
    rows <- d |> filter(player == who) |> arrange(distance) |>
      mutate(label = factor(label, levels = label))
    tally <- sprintf("%d of %d on the right side, %+d points",
                     sum(rows$right), nrow(rows),
                     sum(if_else(rows$right, rows$wage, -rows$wage)))
    chart <- plot_ly(rows, y = ~label, x = ~distance, type = "bar",
                     orientation = "h", height = 200,
                     marker = list(color = ~if_else(right, ou_col$ink, "#b9c0cc")),
                     customdata = ~sprintf("%s (%s), %s on pace",
                                           team, record, str_to_title(pace)),
                     hovertemplate = "%{customdata}<br>Distance %{x:.1f}<extra></extra>") |>
      layout(xaxis = list(range = c(0, x_max), title = "",
                          gridcolor = "#e6eae2", zeroline = FALSE),
             yaxis = list(title = "", automargin = TRUE),
             margin = list(t = 4, b = 24, r = 10), bargap = 0.3) |>
      ou_plotly()
    tagList(tags$p(class = "ou-update-player",
                   tags$b(sprintf("%d. %s", i, who)), tags$br(), tally),
            chart)
  })
  tagList(
    tags$style(HTML(".ou-update-player { margin: 1.2em 0 0.2em; }")),
    charts)
}

update_read_extra <- function(u, dir) {
  u$teams <- read_csv(file.path(dir, "team_chances.csv"), show_col_types = FALSE)
  u$swing <- read_csv(file.path(dir, "team_swing.csv"), show_col_types = FALSE)
  u
}

pace_shading <- function(dt, column) {
  DT::formatStyle(dt, column, backgroundColor = DT::styleEqual(
    c("Over", "Under"), c(ou_col$over_pale, ou_col$under_pale)))
}

# Each team's pace that day and its chance to finish Over, from that day's
# simulations, most likely Over first
update_team_chances_table <- function(u, projections) {
  shown <- u$teams |>
    left_join(select(projections, team, win_projection), by = "team") |>
    arrange(desc(p_over)) |>
    transmute(Team = update_nickname(team), Record = record, Line = win_projection,
              `On pace for` = str_to_title(pace),
              `Chance Over` = update_pct(p_over))
  DT::datatable(shown, rownames = FALSE,
                options = list(dom = "t", pageLength = nrow(shown), ordering = FALSE,
                               columnDefs = list(list(className = "dt-right",
                                                      targets = c(2, 4))))) |>
    pace_shading("On pace for")
}

# For each player, the n teams whose finish moves their chance to finish
# first the most: which way to root, and the chance each way
update_swing_table <- function(u, n = 3) {
  order <- update_rank(u$standings)$Player
  shown <- u$swing |>
    mutate(gap = p_first_over - p_first_under,
           root = if_else(gap > 0, "Over", "Under"),
           if_yes = if_else(gap > 0, p_first_over, p_first_under),
           if_no = if_else(gap > 0, p_first_under, p_first_over)) |>
    group_by(player) |>
    slice_max(abs(gap), n = n, with_ties = FALSE) |>
    ungroup() |>
    mutate(player = factor(player, levels = order)) |>
    arrange(player, desc(abs(gap))) |>
    # Nicknames and short headers keep the chances on a phone screen; the
    # text above the table says what the two chance columns are
    transmute(Player = as.character(player), Team = update_nickname(team),
              `Root for` = root,
              `If it does` = update_pct(if_yes),
              `If not` = update_pct(if_no))
  DT::datatable(shown, rownames = FALSE,
                options = list(dom = "t", pageLength = nrow(shown), ordering = FALSE,
                               columnDefs = list(list(className = "dt-right",
                                                      targets = 3:4)))) |>
    pace_shading("Root for")
}

# Picks on the right side of the line that day, by wager size
update_wager_table <- function(u) {
  tiers <- c("15s", "12 to 14", "9 to 11", "6 to 8")
  p <- u$picks |>
    mutate(right = choice == pace,
           tier = factor(case_when(wage == 15 ~ "15s", wage >= 12 ~ "12 to 14",
                                   wage >= 9 ~ "9 to 11", TRUE ~ "6 to 8"),
                         levels = tiers))
  cell <- function(r, n) sprintf("%d of %d", r, n)
  by_player <- p |>
    group_by(Player = player, tier) |>
    summarize(v = cell(sum(right), n()), .groups = "drop") |>
    mutate(Player = factor(Player, levels = update_rank(u$standings)$Player)) |>
    arrange(Player, tier) |>
    mutate(Player = as.character(Player)) |>
    pivot_wider(names_from = tier, values_from = v)
  group <- p |>
    group_by(tier) |>
    summarize(v = sprintf("%s (%.0f%%)", cell(sum(right), n()), 100 * mean(right)),
              .groups = "drop") |>
    pivot_wider(names_from = tier, values_from = v) |>
    mutate(Player = "Everyone", .before = 1)
  shown <- bind_rows(by_player, group)
  css <- tags$style(HTML(sprintf(
    "#q1_wagers table.dataTable tbody tr:last-child td { border-top: 3px solid %s !important; font-weight: 600; }",
    ou_col$ink)))
  tagList(css, DT::datatable(
    shown, rownames = FALSE, elementId = "q1_wagers",
    options = list(dom = "t", pageLength = nrow(shown), ordering = FALSE,
                   columnDefs = list(list(className = "dt-right", targets = 1:4)))))
}
