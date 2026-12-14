# =====================================================================
# Team 7 — xG project: SHARED DATA LOADER
# Everyone pastes this SAME code at the top of their individual report.
# Do not change it on your own: propose changes to the team first.
# Seasons: 2020/21–2023/24 (season_end_year 2021–2024).
# =====================================================================

library(dplyr)
library(readr)
library(tidyr)
library(stringr)

SEASONS  <- 2021:2024                 # season_end_year (2021 = 2020/21)
DATA_DIR <- "data"                    # local cache folder (add to .gitignore)
dir.create(DATA_DIR, showWarnings = FALSE)
REL <- "https://github.com/JaseZiv/worldfootballR_data/releases/download/"

# Download each file once, then read it from the local cache
get_rds <- function(path) {
  local <- file.path(DATA_DIR, basename(path))
  if (!file.exists(local)) {
    download.file(paste0(REL, path), local, mode = "wb", quiet = TRUE)
  }
  readRDS(local)
}

# ---- Team-name crosswalk: everything uses FBref spelling ------------
fix_team <- function(x) {
  recode(x,
         "Manchester United"       = "Manchester Utd",
         "Newcastle United"        = "Newcastle Utd",
         "Wolverhampton Wanderers" = "Wolves",
         "Nottingham Forest"       = "Nott'ham Forest",
         "Leicester"               = "Leicester City",
         "Leeds"                   = "Leeds United",
         "Sheffield United"        = "Sheffield Utd",
         "Luton"                   = "Luton Town",
         "West Bromwich Albion"    = "West Brom",
         "Norwich"                 = "Norwich City",
         "Ipswich"                 = "Ipswich Town"
  )
}

# ---- 1. Understat shots (one row per shot) ---------------------------
# h_a is blank for 2022/23–2023/24; home_away holds it there, so combine.
# Own goals: h_a is the own-goal scorer's side, so credit the other team.
shots_us <- get_rds("understat_shots/EPL_shot_data.rds") |>
  mutate(season_end_year = as.integer(season) + 1L) |>
  filter(season_end_year %in% SEASONS) |>
  mutate(
    side        = coalesce(h_a, home_away),
    home_team   = fix_team(home_team),
    away_team   = fix_team(away_team),
    team        = if_else(side == "h", home_team, away_team),
    opponent    = if_else(side == "h", away_team, home_team),
    is_penalty  = situation == "Penalty",
    is_goal     = result == "Goal",
    is_own_goal = result == "OwnGoal",
    goal_for    = case_when(is_goal ~ team, is_own_goal ~ opponent),
    minute      = as.numeric(minute),
    xG          = as.numeric(xG),
    match_id    = as.integer(match_id)
  ) |>
  select(season_end_year, match_id, date, home_team, away_team, side,
         team, opponent, minute, player, result, is_goal, is_own_goal,
         goal_for, is_penalty, situation, lastAction, shotType, X, Y, xG)

# ---- 2. FBref shots (one row per shot; has post-shot xG) -------------
# PSxG exists only for on-target shots. Penalties: "(pen)" in Player.
shots_fb <- get_rds("fb_match_shooting/ENG_M_1st_match_shooting.rds") |>
  filter(Season_End_Year %in% SEASONS) |>
  transmute(
    season_end_year = as.integer(Season_End_Year),
    match_url  = MatchURL, date = Date, team = Squad, home_away = Home_Away,
    half       = Match_Half, minute = Minute, player = Player,
    is_penalty = str_detect(Player, fixed("(pen)")),
    outcome    = Outcome,
    xg         = suppressWarnings(as.numeric(xG)),
    psxg       = suppressWarnings(as.numeric(PSxG)),
    distance   = suppressWarnings(as.numeric(Distance)),
    body_part  = `Body Part`, sca1 = Event_SCA_1, sca2 = Event_SCA_2
  )

# ---- 3. Match results (one row per match) ----------------------------
results <- get_rds("match_results/ENG_match_results.rds") |>
  filter(Competition_Name == "Premier League", Season_End_Year %in% SEASONS) |>
  transmute(season_end_year = as.integer(Season_End_Year), date = Date,
            home_team = Home, away_team = Away,
            home_goals = HomeGoals, away_goals = AwayGoals,
            home_xg = Home_xG, away_xg = Away_xG)

# ---- 4. Team-season table (one row per team per season) --------------
# "_for" = the team's own numbers; "_against" = its opponents' numbers.
team_file <- function(name) {
  get_rds(paste0("fb_big5_advanced_season_stats/", name, ".rds")) |>
    filter(Comp == "Premier League", Season_End_Year %in% SEASONS) |>
    mutate(season_end_year = as.integer(Season_End_Year), team = Squad)
}

for_against <- function(df, cols) {
  df |>
    select(season_end_year, team, Team_or_Opponent, all_of(cols)) |>
    pivot_wider(names_from = Team_or_Opponent, values_from = all_of(cols),
                names_glue = "{.value}_{ifelse(Team_or_Opponent == 'team', 'for', 'against')}")
}

std <- team_file("big5_team_standard") |>
  filter(Team_or_Opponent == "team") |>
  transmute(season_end_year, team, matches = MP_Playing, possession = Poss)

shoot <- team_file("big5_team_shooting") |>
  rename(shots = Sh_Standard, npxg = npxG_Expected,
         npxg_per_shot = npxG_per_Sh_Expected, shot_dist = Dist_Standard) |>
  for_against(c("shots", "npxg", "npxg_per_shot", "shot_dist"))

keep <- team_file("big5_team_keepers_adv") |>
  rename(psxg = PSxG_Expected) |>
  for_against("psxg") |>
  # keepers file: "team" row = PSxG the team FACED, "opponent" row = PSxG it CREATED
  rename(psxg_created = psxg_against, psxg_faced = psxg_for)

def <- team_file("big5_team_defense") |>
  filter(Team_or_Opponent == "team") |>
  transmute(season_end_year, team,
            tackles = Tkl_Tackles, tackles_att3rd = `Att 3rd_Tackles`,
            att3rd_tackle_share = tackles_att3rd / tackles)

poss <- team_file("big5_team_possession") |>
  rename(box_touches = `Att Pen_Touches`) |>
  for_against("box_touches")

team_season <- std |>
  left_join(shoot, by = c("season_end_year", "team")) |>
  left_join(keep,  by = c("season_end_year", "team")) |>
  left_join(def,   by = c("season_end_year", "team")) |>
  left_join(poss,  by = c("season_end_year", "team"))

# ---- Checks: stop if something is off --------------------------------
stopifnot(
  nrow(team_season) == 20 * length(SEASONS),
  all(team_season$matches == 38),
  !anyNA(shots_us$team),
  all(unique(shots_us$team) %in% team_season$team)   # crosswalk complete
)

message("Shared data loaded: ", nrow(shots_us), " Understat shots, ",
        nrow(shots_fb), " FBref shots, ", nrow(team_season), " team-seasons.")