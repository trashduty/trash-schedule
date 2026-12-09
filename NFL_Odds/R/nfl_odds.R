library(dplyr)
library(tidyr)
library(readr)
library(janitor)
library(nflreadr)
library(httr)
library(jsonlite)
library(glue)
library(lubridate)

get_odds_api <- function(sport = "americanfootball_nfl", 
                         apiKey = Sys.getenv("ODDS_API_KEY"), 
                         regions = "us,us2",
                         markets = "spreads,totals", 
                         year = nflreadr::get_current_season(roster = TRUE), 
                         oddsFormat = "american"){

  # Capture one consistent cutoff time for the entire API pull. Games at or
  # after kickoff are excluded so in-game/live lines never enter the model.
  pipeline_started_utc <- lubridate::now(tzone = "UTC")
  
  load_reg_schedule <- function(yr) {
    tryCatch(
      nflreadr::load_schedules(seasons = yr) |>
        filter(game_type == "REG") |>
        mutate(gameday = as_date(gameday)) |>
        filter(!is.na(gameday)),
      error = function(e) data.frame()
    )
  }

  reg_games   <- load_reg_schedule(year)
  active_year <- year
  if (nrow(reg_games) == 0) {
    active_year <- year - 1L
    message("No regular-season schedule data for season ", year,
            ". Falling back to season ", active_year, ".")
    reg_games <- load_reg_schedule(active_year)
    if (nrow(reg_games) == 0) {
      message("No regular-season schedule data available for season ", active_year,
              " either. Exiting gracefully.")
      return(invisible(NULL))
    }
  }

  schedule_summary <- reg_games |>
    summarise(first_game_date = min(gameday)) |>
    mutate(
      first_game_weekday = wday(first_game_date, week_start = 1),
      days_back_to_wednesday = case_when(
        first_game_weekday >= 3 ~ first_game_weekday - 3,
        first_game_weekday < 3 ~ first_game_weekday + 4
      ),
      week_one_wednesday = first_game_date - days(days_back_to_wednesday)
    )

  if (is.na(schedule_summary$first_game_date) || is.infinite(schedule_summary$first_game_date)) {
    message("No regular-season schedule data is available for season ", active_year,
            ". The script cannot determine week numbers during the off-season.")
    return(invisible(NULL))
  }

  week_one_wednesday <- schedule_summary |> pull(week_one_wednesday)
  
  url <- glue::glue("https://api.the-odds-api.com/v4/sports/{sport}/odds/?apiKey={apiKey}&regions={regions}&markets={markets}&oddsFormat={oddsFormat}")
  
  response <- httr::GET(url, httr::add_headers(
    'Accept' = 'application/json',
    'Authorization' = apiKey))
  
  if (httr::status_code(response) != 200) {
    print(paste0("Request failed with status ", httr::status_code(response)))
  }
  
  extracted_data <- httr::content(response, "text", encoding = "UTF-8")
  api_data <- jsonlite::fromJSON(extracted_data, flatten = TRUE)

  if (!is.data.frame(api_data)) {
    api_msg <- if (is.list(api_data) && !is.null(api_data$message)) api_data$message else paste("received object of class:", paste(class(api_data), collapse = ", "))
    message("Odds API did not return valid game data. ", api_msg)
    return(invisible(NULL))
  }

  if (nrow(api_data) == 0) {
    message("Odds API returned an empty dataset. No games are currently available.")
    return(invisible(NULL))
  }
  
  teams <- nflreadr::load_teams() |> 
    select(team_abbr, team_name)
  
  api_unnested <- api_data |> 
    unnest(bookmakers, names_repair = "unique") |>
    unnest(markets, names_repair = "unique") |>
    unnest(outcomes, names_repair = "unique") |> 
    janitor::clean_names() |> 
    rename(bookmaker_id = key_7, market = key_10, bookmaker = title, 
           last_update_api = last_update_9, last_update_markets = last_update_11) |> 
    filter(bookmaker_id %in% c("betmgm", "betrivers", "draftkings", "fanduel", 
                               "espnbet", "fanatics", "williamhill_us", "circasports")) |>
    mutate(
      commence_time_parsed = ymd_hms(commence_time, tz = "UTC"),
      commence_time_est = with_tz(commence_time_parsed, tzone = "America/New_York"),
      game_date_est = as_date(commence_time_est),
      game_time_est = format(commence_time_est, "%I:%M %p"),
      commence_ny = as_date(commence_time_est)
    ) |>
    # Drop games as soon as kickoff arrives. This prevents sportsbook live
    # lines from being mixed into pregame spreads and totals calculations.
    filter(
      !is.na(commence_time_parsed),
      commence_time_parsed > pipeline_started_utc
    ) |>
    left_join(teams, by = c("home_team" = "team_name")) |> 
    rename(home_abbr = team_abbr) |> 
    left_join(teams, by = c("away_team" = "team_name")) |> 
    rename(away_abbr = team_abbr) |> 
    mutate(week = case_when(
      commence_ny < week_one_wednesday ~ 0,
      TRUE ~ as.numeric(floor((commence_ny - week_one_wednesday) / 7) + 1)
    )) |> 
    mutate(week = if_else(week == 23, 22, week)) |> 
    select(
      week,
      game_date_est,
      game_time_est,
      commence_ny,
      bookmaker_id,
      bookmaker,
      last_update_api,
      last_update_markets,
      market,
      home_team,
      home_abbr,
      away_team,
      away_abbr,
      name,
      price,
      point
    )
  
  if (nrow(api_unnested) == 0) {
    message(
      "Odds API returned no upcoming NFL games after the kickoff filter. ",
      "Existing output files will not be overwritten."
    )
    return(invisible(NULL))
  }

  return(api_unnested)
}

api_data <- get_odds_api()

if (!is.null(api_data)) {
  margin <- read_csv("NFL_Odds/Data/interpolated_2d_margin_probs.csv",
                     show_col_types = FALSE) |>
    janitor::clean_names()
  
  lookup <- read_csv("NFL_Odds/Data/NFL_Totals_Lookup_Stratified_By_Spread.csv",
                     show_col_types = FALSE) |>
    janitor::clean_names()
  
  model_raw <- read_csv("Week 1 model pred_updated.csv",
                        show_col_types = FALSE) |>
    janitor::clean_names() |> 
    select(-c(offensive_expected_points_season:proe))
  
  teams <- nflreadr::load_teams() |> 
    select(team_abbr, team_logo_espn, team_name)
  
  calc_implied_odds <- function(odds) {
    ifelse(odds < 0,
           abs(odds) / (abs(odds) + 100),
           100 / (odds + 100))
  }
  
  api_spreads <- api_data |> 
    filter(market == "spreads") |> 
    left_join(teams, by = c("name" = "team_name")) |> 
    rename(team = team_abbr) |> 
    mutate(game = paste0(away_abbr, "@", home_abbr)) |> 
    select(
      week,
      game,
      game_date_est,
      game_time_est,
      last_update_api,
      bookmaker_id,
      bookmaker,
      home_abbr,
      away_abbr,
      name,
      spread = point,
      spread_price = price,
      team,
      team_logo_espn
    )
  
  api_totals <- api_data |> 
    filter(market == "totals") |> 
    mutate(game = paste0(away_abbr, "@", home_abbr)) |> 
    select(week, game, bookmaker_id, bookmaker, name, total_price = price, total = point)
    
  odds_calculated <- model_raw |> 
    mutate(team = clean_team_abbrs(team)) |> 
    select(-spread) |> 
    left_join(
      select(
        api_spreads,
        week,
        team,
        game,
        game_date_est,
        game_time_est,
        spread,
        spread_price,
        last_update_api,
        team_logo_espn,
        bookmaker_id,
        bookmaker
      ), 
      by = c("week", "team")
    ) |> 
    mutate(
      median_spread_raw = median(spread, na.rm = TRUE),
      .by = c(game, team),
      .after = spread
    ) |>
    mutate(
      median_abs_spread_raw = median(abs(spread), na.rm = TRUE),
      .by = game,
      .after = median_spread_raw
    ) |>
    mutate(
      # Use one consensus absolute spread for the game and apply the correct
      # direction for each team. This guarantees inverse displayed lines.
      median_spread = case_when(
        is.na(median_spread_raw) | is.na(median_abs_spread_raw) ~ NA_real_,
        median_spread_raw < 0 ~ -(round(median_abs_spread_raw * 2) / 2),
        median_spread_raw > 0 ~  (round(median_abs_spread_raw * 2) / 2),
        TRUE ~ 0
      )
    ) |>
    mutate(true_spread = ((model_prediction * 0.35) + (median_spread * 0.65)),  
           .after = spread) |> 
    mutate(true_spread = round(true_spread * 2) / 2) |> 
    mutate(spread = round(spread * 2) / 2, .after = spread) |> 
    left_join(margin, by = c("spread" = "market_line", "true_spread" = "true_line")) |> 
    rename(
      spread_cover_probability = cover_probability, 
      spread_push_probability = push_probability, 
      spread_loss_probability = loss_probability
    ) |> 
    mutate(implied_odds_spread = calc_implied_odds(spread_price)) |> 
    mutate(spread_edge = spread_cover_probability - implied_odds_spread) |> 
    select(
      week,
      team,
      game,
      team_logo_espn,
      game_date_est,
      game_time_est,
      true_spread,
      median_spread,
      spread,
      spread_price,
      spread_cover_probability,
      spread_edge,
      bookmaker_id,
      bookmaker,
      raw_model,
      last_update_api
    ) |> 
    mutate(
      distance_from_median = abs(spread - median_spread)
    ) |>
    group_by(week, game, team) |>
    arrange(
      distance_from_median,
      desc(spread_edge),
      bookmaker,
      .by_group = TRUE
    ) |>
    mutate(
      median_line_row = row_number() == 1
    ) |>
    arrange(
      desc(spread_edge),
      bookmaker,
      .by_group = TRUE
    ) |>
    mutate(
      # Circa contributes to the market line but is ineligible for Best Book.
      highest_edge_row = row_number() == match(TRUE, bookmaker_id != "circasports", nomatch = 0L)
    ) |>
    ungroup() |> 
    arrange(week, game, team, -spread_edge)
  
  spread_summary <- odds_calculated |> 
    summarise(
      game_date_est = first(game_date_est),
      game_time_est = first(game_time_est),
      last_update_api = max(last_update_api, na.rm = TRUE), 
      # first() guarantees exactly one result even if duplicate sportsbook
      # rows or an unexpected tie create more than one flagged row.
      model_prediction = first(true_spread[median_line_row]),
      market_line = first(median_spread[median_line_row]),
      market_price = first(spread_price[median_line_row]), 
      cover_probability = first(spread_cover_probability[median_line_row]),
      edge = first(spread_edge[median_line_row]),
      best_book = first(bookmaker[highest_edge_row]),
      best_line = first(spread[highest_edge_row]),
      best_price = first(spread_price[highest_edge_row]), 
      best_cover_probability = first(spread_cover_probability[highest_edge_row]), 
      best_edge = first(spread_edge[highest_edge_row]),
      .by = c(week, game, team, team_logo_espn)
    )

  totals_odds <- odds_calculated |> 
    left_join(api_totals, by = c("week", "game", "bookmaker_id", "bookmaker"),
              relationship = "many-to-many") |> 
    filter(!is.na(name)) |> 
    mutate(bin_cat = case_when(
      abs(spread) <= 3 ~ 1, 
      abs(spread) <= 7 ~ 2, 
      abs(spread) > 7 ~ 3
    )) |> 
    mutate(median_total = median(total), 
           .by = c(game, team), .after = total) |> 
    mutate(true_total = (raw_model * 0.35) + (median_total * 0.65)) |> 
    mutate(true_total = round(true_total * 2) / 2) |> 
    mutate(total = round(total * 2) / 2) |>
    left_join(lookup, 
              by = c("bin_cat" = "spread_bin", 
                     "total" = "market_total", 
                     "true_total")) |> 
    mutate(implied_odds_total = calc_implied_odds(total_price)) |> 
    mutate(probability = case_when(
      name == "Over" ~ over_probability, 
      name == "Under" ~ under_probability, 
      TRUE ~ over_probability
    )) |> 
    mutate(total_probability = probability - implied_odds_total) |> 
    select(
      week,
      team,
      game,
      name,
      true_total,
      total,
      total_price,
      probability,
      edge = total_probability,
      last_update_api,
      bookmaker_id,
      bookmaker
    ) |> 
    arrange(week, team, game, name, -edge) |> 
    group_by(week, team, game, name) |> 
    mutate(
      median_edge_row = row_number(-edge) == ceiling(n()/2),
      highest_edge_row = row_number() == match(
        TRUE, bookmaker_id != "circasports" & !is.na(edge), nomatch = 0L
      )
    ) |> 
    ungroup()
  
  total_summary <- totals_odds |> 
    group_by(week, game) |> 
    summarise(
      model_prediction = first(true_total),
      median_over_line = first(total[median_edge_row & name == "Over"]),
      median_over_price = first(total_price[median_edge_row & name == "Over"]),
      median_over_cover_probability = first(probability[median_edge_row & name == "Over"]),
      median_over_edge = first(edge[median_edge_row & name == "Over"]),
      median_under_line = first(total[median_edge_row & name == "Under"]),
      median_under_price = first(total_price[median_edge_row & name == "Under"]),
      median_under_cover_probability = first(probability[median_edge_row & name == "Under"]),
      median_under_edge = first(edge[median_edge_row & name == "Under"]),
      best_over_book = first(bookmaker[highest_edge_row & name == "Over"]),
      best_over_line = first(total[highest_edge_row & name == "Over"]),
      best_over_price = first(total_price[highest_edge_row & name == "Over"]),
      best_over_cover_probability = first(probability[highest_edge_row & name == "Over"]),
      best_over_edge = first(edge[highest_edge_row & name == "Over"]),
      best_under_book = first(bookmaker[highest_edge_row & name == "Under"]),
      best_under_line = first(total[highest_edge_row & name == "Under"]),
      best_under_price = first(total_price[highest_edge_row & name == "Under"]),
      best_under_cover_probability = first(probability[highest_edge_row & name == "Under"]),
      best_under_edge = first(edge[highest_edge_row & name == "Under"]),
      .groups = "drop"
    ) 
  
  if (nrow(spread_summary) == 0 || nrow(total_summary) == 0) {
    stop(
      paste0(
        "NFL pipeline produced zero rows for spreads or totals ",
        "(spreads: ", nrow(spread_summary),
        ", totals: ", nrow(total_summary), "). ",
        "Existing output files were not overwritten."
      ),
      call. = FALSE
    )
  }

  write_csv(total_summary, "NFL_Odds/Data/totals_odds.csv")
  write_csv(spread_summary, "NFL_Odds/Data/spreads_odds.csv")
} else {
  message("No active NFL games found. Exiting gracefully (off-season or API unavailable).")
}
