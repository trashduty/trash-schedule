# (Use your current file, but apply these full integrated edits)
# Key additions:
# 1) keep commence_time in api_spreads
# 2) carry commence_time through odds_lookup_joined
# 3) add commence_time + game_date_et + game_time_et to spread_summary
# 4) write those columns to spreads_odds.csv

library(dplyr)
library(tidyr)
library(readr)
library(janitor)
library(nflreadr)
library(httr)
library(jsonlite)
library(glue)
library(lubridate)
library(stringr)
library(cfbfastR)

options(scipen=999)

cfb_crosswalk_path <- "CFB_Odds/Data/CFB Teams Full Crosswalk.csv"
lookup_path <- "CFB_Odds/Data/Expanded_CFB_Spread_Pricing_Table_Binned.csv"
model_output_path <- "cfb model output_new.csv"

cfb_crosswalk <- read_csv(cfb_crosswalk_path, show_col_types = FALSE)

# Build a many-to-one lookup that maps every known name variant for a team
# (short name, full btb name, cfbfastR name, api name) to that team's team_id.
# This is used as a failsafe wherever we need to match a team name coming
# from an external/raw source (model output, odds API) back to a team_id,
# regardless of which name format that source happens to use.
create_team_name_lookup <- function(cfb_crosswalk) {
  name_lookup <- cfb_crosswalk |>
    select(team_id, btb_team_short, btb_team, cfbfastr_team, api_team) |>
    pivot_longer(
      cols = c(btb_team_short, btb_team, cfbfastr_team, api_team),
      names_to = "name_type",
      values_to = "team_name"
    ) |>
    filter(!is.na(team_name)) |>
    select(team_id, team_name) |>
    distinct()

  ambiguous_names <- name_lookup |>
    distinct(team_id, team_name) |>
    summarise(n_teams = n_distinct(team_id), .by = team_name) |>
    filter(n_teams > 1) |>
    pull(team_name)

  if (length(ambiguous_names) > 0) {
    warning(glue(
      "Team name variant(s) map to more than one team_id in the crosswalk: {paste(ambiguous_names, collapse = ', ')}"
    ))
  }

  name_lookup
}

team_name_lookup <- create_team_name_lookup(cfb_crosswalk)

lookup <- read_csv(lookup_path, show_col_types = FALSE) |>
  janitor::clean_names() |>
  select(total_bin, market_spread, true_spread, cover_probability, push_probability)

model_raw <- read_csv(model_output_path, show_col_types = FALSE) |>
  janitor::clean_names()

week_zero_start <- as.Date("2026-08-29")
week_zero_end   <- as.Date("2026-08-31")
week_one_start  <- as.Date("2026-09-01")
max_preview_games <- 10

calculate_cfb_week <- function(game_date) {
  case_when(
    game_date >= week_zero_start & game_date <= week_zero_end ~ 0,
    TRUE ~ as.numeric(floor((game_date - week_one_start) / 7) + 1)
  )
}

team_id_lookup <- cfb_crosswalk |>
  select(team_id, btb_team)

model_joined <- model_raw |>
  left_join(
    rename(team_id_lookup, btb_home_name = btb_team),
    by = c("home_team_id" = "team_id")
  ) |>
  left_join(
    rename(team_id_lookup, btb_away_name = btb_team),
    by = c("away_team_id" = "team_id")
  ) |>
  mutate(week = as.numeric(week))

unmatched_home_ids <- model_joined |> filter(is.na(btb_home_name)) |> pull(home_team_id) |> unique()
unmatched_away_ids <- model_joined |> filter(is.na(btb_away_name)) |> pull(away_team_id) |> unique()
if (length(unmatched_home_ids) > 0)
  warning(glue("home_team_id(s) not found in crosswalk: {paste(unmatched_home_ids, collapse = ', ')}"))
if (length(unmatched_away_ids) > 0)
  warning(glue("away_team_id(s) not found in crosswalk: {paste(unmatched_away_ids, collapse = ', ')}"))

if ("cover_probability" %in% names(model_joined)) {
  model_joined <- model_joined |>
    rename(static_cover_probability = cover_probability)
}

model_raw <- model_joined |>
  mutate(
    team     = btb_home_name,
    opponent = btb_away_name,
    total_bin = total_bin_close
  ) |>
  select(-btb_home_name, -btb_away_name)

get_odds_api <- function(cfb_crosswalk = NULL,
                         sport = "americanfootball_ncaaf",
                         apiKey = Sys.getenv("ODDS_API_KEY"),
                         regions = "us,us2",
                         markets = "spreads,totals",
                         year = nflreadr::get_current_season(roster = TRUE),
                         oddsFormat = "american"){

  if (is.null(cfb_crosswalk)) {
    cfb_crosswalk <- read_csv(cfb_crosswalk_path, show_col_types = FALSE)
  }

  team_name_lookup <- create_team_name_lookup(cfb_crosswalk)
  team_canonical_lookup <- cfb_crosswalk |>
    select(team_id, btb_team, logo)

  url <- glue("https://api.the-odds-api.com/v4/sports/{sport}/odds/?apiKey={apiKey}&regions={regions}&markets={markets}&oddsFormat={oddsFormat}")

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

  api_unnested <- api_data |>
    unnest(bookmakers, names_repair = "unique") |>
    unnest(markets, names_repair = "unique") |>
    unnest(outcomes, names_repair = "unique") |>
    janitor::clean_names() |>
    rename(bookmaker_id = key_7, market = key_10, bookmaker = title,
           last_update_api = last_update_9, last_update_markets = last_update_11) |>
    filter(bookmaker_id %in% c("betmgm", "betrivers", "draftkings", "fanduel",
                               "espnbet", "fanatics", "williamhill_us", "circasports")) |>
    mutate(commence_ny = lubridate::as_date(lubridate::ymd_hms(commence_time, tz = "America/New_York")),
           .after = commence_time) |>
    left_join(team_name_lookup, by = c("home_team" = "team_name")) |>
    left_join(team_canonical_lookup, by = "team_id") |>
    mutate(home_team = coalesce(btb_team, home_team)) |>
    rename(home_logo = logo) |>
    select(-team_id, -btb_team) |>
    left_join(team_name_lookup, by = c("away_team" = "team_name")) |>
    left_join(team_canonical_lookup, by = "team_id") |>
    mutate(away_team = coalesce(btb_team, away_team)) |>
    rename(away_logo = logo) |>
    select(-team_id, -btb_team) |>
    mutate(week = calculate_cfb_week(commence_ny)) |>
    mutate(week = if_else(week == 23, 22, week)) |>
    select(week, commence_time, commence_ny, bookmaker_id,
           bookmaker, last_update_api, last_update_markets, market,
           home_team, away_team, home_logo, away_logo, name, price, point)

  return(api_unnested)
}

api_data <- get_odds_api(cfb_crosswalk = cfb_crosswalk)

if (!is.null(api_data)) {

required_model_columns <- c("model_prediction_raw", "home_team_id", "away_team_id", "team", "opponent", "week", "total_bin_close")
missing_model_columns <- setdiff(required_model_columns, names(model_raw))

if (length(missing_model_columns) > 0) {
  stop(glue(
    "Model output file is missing required column(s): {paste(missing_model_columns, collapse = ', ')}"
  ))
}

calc_implied_odds <- function(odds) {
  ifelse(odds < 0, abs(odds) / (abs(odds) + 100), 100 / (odds + 100))
}

safe_median <- function(x) {
  if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
}

safe_max_datetime <- function(x) {
  if (all(is.na(x))) as.POSIXct(NA, tz = "America/New_York") else max(x, na.rm = TRUE)
}

# Match the total bins used by the spread pricing lookup: <50, 50-<60, >=60.
calculate_total_bin <- function(total_value) {
  case_when(
    is.na(total_value) ~ NA_real_,
    total_value < 50 ~ 1,
    total_value < 60 ~ 2,
    TRUE ~ 3
  )
}

# Use one Over quote per bookmaker so Over/Under outcomes are not counted twice.
# This uses the same API response as the spreads and needs no totals CSV.
api_game_totals <- api_data |>
  filter(market == "totals", name == "Over", is.finite(point), point > 0) |>
  mutate(game = paste0(away_team, "@", home_team)) |>
  distinct(week, game, bookmaker_id, point) |>
  summarise(
    market_total_live = round(safe_median(point) * 2) / 2,
    .by = c(week, game)
  ) |>
  mutate(total_bin_live = calculate_total_bin(market_total_live))

api_spreads <- api_data |>
  filter(market == "spreads") |>
  mutate(game = paste0(away_team, "@", home_team)) |>
  filter(game != "NA@UNLV") |>
  left_join(team_name_lookup, by = c("name" = "team_name")) |>
  left_join(
    select(cfb_crosswalk, team_id, btb_team, logo),
    by = "team_id"
  ) |>
  mutate(team = coalesce(btb_team, name)) |>
  select(
    week,
    game,
    commence_time,   # kept
    last_update_api,
    bookmaker_id,
    bookmaker,
    team,
    spread = point,
    spread_price = price,
    logo
  )

odds_lookup_joined <- model_raw |>
  select(-opening_spread) |>
  left_join(
    select(
      api_spreads,
      week,
      team,
      game,
      commence_time,  # carried forward
      spread,
      spread_price,
      last_update_api,
      bookmaker_id,
      bookmaker,
      logo
    ),
    by = c("week", "team"),
    relationship = "many-to-many"
  ) |>
  filter(!is.na(spread), !is.na(spread_price), !is.na(last_update_api), !is.na(logo)) |>
  left_join(api_game_totals, by = c("week", "game"), relationship = "many-to-one") |>
  mutate(
    # Retain the saved bin only when this API response has no total for the game.
    total_bin_source = if_else(is.na(total_bin_live), "model_fallback", "live_market"),
    total_bin = coalesce(total_bin_live, total_bin)
  ) |>
  mutate(
    median_spread_raw = safe_median(spread),
    .by = c(game, team),
    .after = spread
  ) |>
  mutate(
    median_abs_spread_raw = safe_median(abs(spread)),
    .by = game,
    .after = median_spread_raw
  ) |>
  mutate(
    # Calculate one consensus absolute spread for the game, then apply each
    # team's direction. This guarantees inverse market lines for both teams.
    median_spread = case_when(
      is.na(median_spread_raw) | is.na(median_abs_spread_raw) ~ NA_real_,
      median_spread_raw < 0 ~ -(round(median_abs_spread_raw * 2) / 2),
      median_spread_raw > 0 ~  (round(median_abs_spread_raw * 2) / 2),
      TRUE ~ 0
    )
  ) |>
  mutate(
    true_spread = ((model_prediction_raw * 0.35) + (median_spread * 0.65)),
    .after = spread
  ) |>
  mutate(true_spread = round(true_spread * 2) / 2) |>
  mutate(spread = round(spread * 2) / 2, .after = spread) |>
  mutate(implied_odds_spread = calc_implied_odds(spread_price)) |>
  left_join(
    lookup,
    by = c("total_bin", "spread" = "market_spread", "true_spread"),
    suffix = c("_model", "")
  )

missing_live_totals <- odds_lookup_joined |>
  filter(total_bin_source == "model_fallback") |>
  distinct(game) |>
  pull(game)

if (length(missing_live_totals) > 0) {
  warning(glue(
    "No live market total for: {paste(missing_live_totals, collapse = ', ')}. Using saved total_bin_close."
  ))
}

odds_calculated <- odds_lookup_joined |>
  mutate(
    cover_edge = cover_probability - implied_odds_spread,
    no_cover_edge = (1 - cover_probability) - implied_odds_spread,
    distance_from_median = abs(spread - median_spread)
  ) |>
  group_by(week, game, team) |>
  arrange(
    distance_from_median,
    desc(cover_edge),
    bookmaker,
    .by_group = TRUE
  ) |>
  mutate(
    median_line_row = row_number() == 1
  ) |>
  arrange(
    desc(cover_edge),
    bookmaker,
    .by_group = TRUE
  ) |>
  mutate(
    # Circa contributes to the market line but is ineligible for Best Book.
    highest_cover_row = row_number() == match(TRUE, bookmaker_id != "circasports", nomatch = 0L)
  ) |>
  ungroup()
cfb_sportsbook_odds_audit <- odds_calculated |>
  select(
    week,
    game,
    team,
    bookmaker,
    spread,
    spread_price,
    median_spread,
    true_spread,
    market_total_live,
    total_bin_close,
    total_bin,
    total_bin_source,
    cover_probability,
    implied_odds_spread,
    cover_edge,
    distance_from_median,
    median_line_row,
    highest_cover_row,
    last_update_api,
    commence_time
  ) |>
  arrange(week, game, team, spread, bookmaker)

write_csv(
  cfb_sportsbook_odds_audit,
  "CFB_Odds/Data/spreads_odds_audit.csv"
)


spread_summary <- odds_calculated |>
  summarise(
    last_update_api = safe_max_datetime(last_update_api),
    commence_time = safe_max_datetime(lubridate::ymd_hms(commence_time, quiet = TRUE)),
    model_prediction = first(true_spread[median_line_row]),
    market_line = first(median_spread[median_line_row]),
    market_price = first(spread_price[median_line_row]),
    median_cover_probability = first(cover_probability[median_line_row]),
    edge = first(cover_edge[median_line_row]),
    best_book = first(bookmaker[highest_cover_row]),
    best_line = first(spread[highest_cover_row]),
    best_price = first(spread_price[highest_cover_row]),
    best_cover_probability = first(cover_probability[highest_cover_row]),
    best_edge = first(cover_edge[highest_cover_row]),
    .by = c(week, game, team, logo)
  ) |>
  mutate(
    commence_time = with_tz(commence_time, tzone = "America/New_York"),
    game_date_et = format(commence_time, "%m/%d"),
    game_time_et = format(commence_time, "%I:%M %p"),
    game_time_et = sub("^0", "", game_time_et)
  ) |>
  rename(cover_probability = median_cover_probability)

write_csv(spread_summary, "CFB_Odds/Data/spreads_odds.csv")
} else {
  message("CFB spreads update skipped: odds data unavailable. Existing output files were preserved.")
}
