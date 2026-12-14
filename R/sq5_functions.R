# =====================================================================
# SQ5 Reusable Analytics Library — Live Game-State xG & Shot Quality
# Author: Konstantinos Gkanas | STA 9750 (Fall 2026)
# =====================================================================

#' Install (if missing) and load required CRAN packages cleanly
#' @param pkgs Character vector of package names.
ensure_packages <- function(pkgs) {
  missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_pkgs) > 0) {
    install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
  }
  invisible(lapply(pkgs, library, character.only = TRUE))
}

#' Safely parse character or Date vectors ("YYYY-MM-DD" or "YYYYMMDD")
#' @param x Vector of dates.
#' @return Date vector.
parse_fb_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  x_chr <- stringr::str_trim(as.character(x))
  out <- suppressWarnings(as.Date(x_chr, format = "%Y-%m-%d"))
  miss <- is.na(out) & !is.na(x_chr)
  if (any(miss)) {
    out[miss] <- suppressWarnings(as.Date(x_chr[miss], format = "%Y%m%d"))
  }
  out
}

#' Standardize game-state palette and unified ggplot2 theme
SQ5_PALETTE <- c(
  "Winning" = "#1b9e77",
  "Drawing" = "#6366f1",
  "Losing"  = "#d95f02"
)

theme_sq5 <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title         = ggplot2::element_text(face = "bold", color = "#0f172a", size = base_size + 2, margin = ggplot2::margin(b = 4)),
      plot.subtitle      = ggplot2::element_text(color = "#475569", size = base_size - 1, margin = ggplot2::margin(b = 10)),
      plot.caption       = ggplot2::element_text(color = "#64748b", size = base_size - 3, hjust = 0, margin = ggplot2::margin(t = 10)),
      axis.title         = ggplot2::element_text(face = "bold", color = "#1e293b", size = base_size - 1),
      axis.text          = ggplot2::element_text(color = "#334155"),
      strip.text         = ggplot2::element_text(face = "bold", color = "#0f172a", size = base_size - 0.5),
      strip.background   = ggplot2::element_rect(fill = "#f1f5f9", color = NA),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major   = ggplot2::element_line(color = "#e2e8f0", linewidth = 0.4),
      legend.position    = "top",
      legend.title       = ggplot2::element_text(face = "bold", color = "#1e293b")
    )
}

#' Reconstruct pre-shot live scoreline, game state, and shot geometry (Understat)
#' @param shots_us Standardized Understat shot log from xg_shared_data.R.
#' @return Enriched shot-level tibble with pre-shot game state and distance metrics.
rebuild_understat_states <- function(shots_us) {
  shots_us |>
    dplyr::group_by(match_id) |>
    dplyr::mutate(shot_seq = dplyr::row_number()) |>
    dplyr::arrange(minute, shot_seq, .by_group = TRUE) |>
    dplyr::mutate(
      home_goal_event   = as.integer(!is.na(goal_for) & goal_for == home_team),
      away_goal_event   = as.integer(!is.na(goal_for) & goal_for == away_team),
      home_goals_before = dplyr::lag(cumsum(home_goal_event), default = 0L),
      away_goals_before = dplyr::lag(cumsum(away_goal_event), default = 0L),
      team_goals_before = dplyr::if_else(side == "h", home_goals_before, away_goals_before),
      opp_goals_before  = dplyr::if_else(side == "h", away_goals_before, home_goals_before),
      goal_diff_before  = team_goals_before - opp_goals_before,
      game_state = factor(
        dplyr::case_when(
          goal_diff_before > 0 ~ "Winning",
          goal_diff_before < 0 ~ "Losing",
          TRUE                 ~ "Drawing"
        ),
        levels = c("Winning", "Drawing", "Losing")
      ),
      goal_diff_bucket = factor(
        dplyr::case_when(
          goal_diff_before <= -2 ~ "Down 2+",
          goal_diff_before == -1 ~ "Down 1",
          goal_diff_before ==  0 ~ "Drawing",
          goal_diff_before ==  1 ~ "Up 1",
          TRUE                   ~ "Up 2+"
        ),
        levels = c("Up 2+", "Up 1", "Drawing", "Down 1", "Down 2+")
      ),
      # Standard 105m x 68m pitch geometry from normalized Understat (X, Y)
      x_num       = suppressWarnings(as.numeric(X)),
      y_num       = suppressWarnings(as.numeric(Y)),
      shot_dist_m = sqrt(((1 - x_num) * 105)^2 + ((y_num - 0.5) * 68)^2),
      in_box      = (x_num >= (1 - 16.5 / 105)) & (abs(y_num - 0.5) <= (20.16 / 68))
    ) |>
    dplyr::ungroup()
}

#' Compute exact elapsed minutes in each game state and goal-diff bucket (Understat)
#' @param shots_sq5 Output from rebuild_understat_states().
#' @param results Match results table from xg_shared_data.R.
#' @return List with match_meta, score_check, and state_minutes.
compute_understat_minutes <- function(shots_sq5, results) {
  match_meta <- shots_sq5 |>
    dplyr::group_by(season_end_year, match_id, home_team, away_team) |>
    dplyr::summarise(
      match_end  = max(90, max(minute, na.rm = TRUE)),
      final_home = sum(home_goal_event),
      final_away = sum(away_goal_event),
      .groups    = "drop"
    )
  
  score_check <- match_meta |>
    dplyr::left_join(results, by = c("season_end_year", "home_team", "away_team")) |>
    dplyr::mutate(
      score_match = (final_home == home_goals) & (final_away == away_goals)
    )
  
  goal_intervals <- shots_sq5 |>
    dplyr::filter(!is.na(goal_for)) |>
    dplyr::group_by(season_end_year, match_id, home_team, away_team) |>
    dplyr::mutate(
      start_min = dplyr::lag(minute, default = 0),
      duration  = pmax(0, minute - start_min),
      home_diff = home_goals_before - away_goals_before
    ) |>
    dplyr::ungroup() |>
    dplyr::select(season_end_year, match_id, home_team, away_team, duration, home_diff)
  
  last_goal_min <- shots_sq5 |>
    dplyr::filter(!is.na(goal_for)) |>
    dplyr::group_by(match_id) |>
    dplyr::summarise(last_min = max(minute), .groups = "drop")
  
  final_intervals <- match_meta |>
    dplyr::left_join(last_goal_min, by = "match_id") |>
    dplyr::mutate(
      last_min  = tidyr::replace_na(last_min, 0),
      duration  = pmax(0, match_end - last_min),
      home_diff = final_home - final_away
    ) |>
    dplyr::select(season_end_year, match_id, home_team, away_team, duration, home_diff)
  
  all_intervals <- dplyr::bind_rows(goal_intervals, final_intervals)
  
  to_team_rows <- function(df, side_flag) {
    df |>
      dplyr::transmute(
        season_end_year,
        match_id,
        team      = if (side_flag == "h") home_team else away_team,
        team_diff = if (side_flag == "h") home_diff else -home_diff,
        game_state = factor(
          dplyr::case_when(
            team_diff > 0 ~ "Winning",
            team_diff < 0 ~ "Losing",
            TRUE          ~ "Drawing"
          ),
          levels = c("Winning", "Drawing", "Losing")
        ),
        goal_diff_bucket = factor(
          dplyr::case_when(
            team_diff <= -2 ~ "Down 2+",
            team_diff == -1 ~ "Down 1",
            team_diff ==  0 ~ "Drawing",
            team_diff ==  1 ~ "Up 1",
            TRUE            ~ "Up 2+"
          ),
          levels = c("Up 2+", "Up 1", "Drawing", "Down 1", "Down 2+")
        ),
        minutes = duration
      )
  }
  
  state_minutes <- dplyr::bind_rows(
    to_team_rows(all_intervals, "h"),
    to_team_rows(all_intervals, "a")
  )
  
  list(
    match_meta    = match_meta,
    score_check   = score_check,
    state_minutes = state_minutes
  )
}

#' Build stoppage-time-separated match-phase dataset using FBref shots + Understat own goals
#' @param shots_fb FBref shot log from xg_shared_data.R.
#' @param shots_us Understat shot log from xg_shared_data.R.
#' @param results Match results table from xg_shared_data.R.
#' @return List containing fb_timeline, fb_score_check, phase_summary_fb, and fb_state_summary.
build_fbref_phase_data <- function(shots_fb, shots_us, results) {
  fb_matches <- results |>
    dplyr::mutate(
      fb_match_id = dplyr::row_number(),
      date        = parse_fb_date(date)
    )
  
  fb_match_lookup <- dplyr::bind_rows(
    fb_matches |> dplyr::transmute(fb_match_id, season_end_year, date, team = home_team, side = "h", home_team, away_team),
    fb_matches |> dplyr::transmute(fb_match_id, season_end_year, date, team = away_team, side = "a", home_team, away_team)
  )
  
  # Deduplicate any duplicate FBref match URLs per team-match (keeps richest table)
  fb_valid_raw <- shots_fb |>
    dplyr::mutate(
      half = suppressWarnings(as.integer(half)),
      date = parse_fb_date(date)
    ) |>
    dplyr::filter(!is.na(half), !is.na(minute), minute != "")
  
  fb_primary_urls <- fb_valid_raw |>
    dplyr::count(season_end_year, date, team, match_url, name = "n_rows") |>
    dplyr::arrange(dplyr::desc(n_rows), match_url) |>
    dplyr::group_by(season_end_year, date, team) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup()
  
  fb_shots_clean <- fb_valid_raw |>
    dplyr::semi_join(fb_primary_urls, by = c("season_end_year", "date", "team", "match_url")) |>
    dplyr::left_join(fb_match_lookup, by = c("season_end_year", "date", "team")) |>
    dplyr::mutate(
      base_min    = as.numeric(stringr::str_extract(minute, "^\\d+")),
      added_min   = tidyr::replace_na(as.numeric(stringr::str_extract(minute, "(?<=\\+)\\d+")), 0),
      t_min       = dplyr::if_else(half == 1L, pmax(0, base_min + added_min), pmax(45, base_min + added_min)),
      is_own_goal = FALSE,
      goal_for    = dplyr::if_else(dplyr::coalesce(outcome == "Goal", FALSE), team, NA_character_)
    ) |>
    dplyr::select(fb_match_id, season_end_year, home_team, away_team, side, team,
                  half, t_min, xg, distance, is_penalty, is_own_goal, goal_for)
  
  og_events <- shots_us |>
    dplyr::filter(is_own_goal) |>
    dplyr::left_join(
      fb_matches |> dplyr::select(fb_match_id, season_end_year, home_team, away_team),
      by = c("season_end_year", "home_team", "away_team")
    ) |>
    dplyr::mutate(
      half     = dplyr::if_else(minute <= 45, 1L, 2L),
      t_min    = dplyr::if_else(half == 1L, pmax(0, minute), pmax(45, minute)),
      xg       = 0,
      distance = NA_real_
    ) |>
    dplyr::select(fb_match_id, season_end_year, home_team, away_team, side, team,
                  half, t_min, xg, distance, is_penalty, is_own_goal, goal_for)
  
  fb_timeline <- dplyr::bind_rows(fb_shots_clean, og_events) |>
    dplyr::filter(!is.na(fb_match_id)) |>
    dplyr::group_by(fb_match_id) |>
    dplyr::mutate(ev_seq = dplyr::row_number()) |>
    dplyr::arrange(half, t_min, ev_seq, .by_group = TRUE) |>
    dplyr::mutate(
      home_goal_event   = as.integer(!is.na(goal_for) & goal_for == home_team),
      away_goal_event   = as.integer(!is.na(goal_for) & goal_for == away_team),
      home_goals_before = dplyr::lag(cumsum(home_goal_event), default = 0L),
      away_goals_before = dplyr::lag(cumsum(away_goal_event), default = 0L),
      team_goals_before = dplyr::if_else(side == "h", home_goals_before, away_goals_before),
      opp_goals_before  = dplyr::if_else(side == "h", away_goals_before, home_goals_before),
      game_state = factor(
        dplyr::case_when(
          team_goals_before > opp_goals_before ~ "Winning",
          team_goals_before < opp_goals_before ~ "Losing",
          TRUE                                 ~ "Drawing"
        ),
        levels = c("Winning", "Drawing", "Losing")
      )
    ) |>
    dplyr::ungroup()
  
  fb_score_check <- fb_timeline |>
    dplyr::group_by(fb_match_id) |>
    dplyr::summarise(
      rebuilt_home = sum(home_goal_event),
      rebuilt_away = sum(away_goal_event),
      .groups      = "drop"
    ) |>
    dplyr::right_join(fb_matches, by = "fb_match_id") |>
    dplyr::mutate(
      rebuilt_home = tidyr::replace_na(rebuilt_home, 0L),
      rebuilt_away = tidyr::replace_na(rebuilt_away, 0L),
      score_match  = (rebuilt_home == home_goals) & (rebuilt_away == away_goals)
    )
  
  half_ends <- tidyr::crossing(fb_matches |> dplyr::select(fb_match_id), half = c(1L, 2L)) |>
    dplyr::left_join(
      fb_timeline |>
        dplyr::group_by(fb_match_id, half) |>
        dplyr::summarise(
          max_t   = max(t_min, na.rm = TRUE),
          h_goals = sum(home_goal_event),
          a_goals = sum(away_goal_event),
          .groups = "drop"
        ),
      by = c("fb_match_id", "half")
    ) |>
    dplyr::mutate(
      h_goals    = tidyr::replace_na(h_goals, 0L),
      a_goals    = tidyr::replace_na(a_goals, 0L),
      half_start = dplyr::if_else(half == 1L, 0, 45),
      half_end   = dplyr::if_else(half == 1L, pmax(45, tidyr::replace_na(max_t, 45)),
                                  pmax(90, tidyr::replace_na(max_t, 90)))
    ) |>
    dplyr::group_by(fb_match_id) |>
    dplyr::arrange(half, .by_group = TRUE) |>
    dplyr::mutate(end_home_diff = cumsum(h_goals) - cumsum(a_goals)) |>
    dplyr::ungroup()
  
  goal_iv_fb <- fb_timeline |>
    dplyr::filter(!is.na(goal_for)) |>
    dplyr::group_by(fb_match_id, half) |>
    dplyr::mutate(
      start_min = dplyr::lag(t_min, default = dplyr::if_else(dplyr::first(half) == 1L, 0, 45)),
      end_min   = t_min,
      home_diff = home_goals_before - away_goals_before
    ) |>
    dplyr::ungroup() |>
    dplyr::select(fb_match_id, half, start_min, end_min, home_diff)
  
  last_goal_half <- fb_timeline |>
    dplyr::filter(!is.na(goal_for)) |>
    dplyr::group_by(fb_match_id, half) |>
    dplyr::summarise(last_min = max(t_min), .groups = "drop")
  
  final_iv_fb <- half_ends |>
    dplyr::left_join(last_goal_half, by = c("fb_match_id", "half")) |>
    dplyr::mutate(
      start_min = dplyr::coalesce(last_min, half_start),
      end_min   = half_end,
      home_diff = end_home_diff
    ) |>
    dplyr::select(fb_match_id, half, start_min, end_min, home_diff)
  
  all_iv_fb <- dplyr::bind_rows(goal_iv_fb, final_iv_fb)
  
  phase_levels <- c("1–15", "16–30", "31–45+", "46–60", "61–75", "76–90+")
  bins_fb <- tibble::tibble(
    half      = c(1L, 1L, 1L, 2L, 2L, 2L),
    phase     = factor(phase_levels, levels = phase_levels),
    bin_start = c(0, 15, 30, 45, 60, 75),
    bin_end   = c(15, 30, Inf, 60, 75, Inf)
  )
  
  phase_iv_fb <- all_iv_fb |>
    dplyr::inner_join(bins_fb, by = "half", relationship = "many-to-many") |>
    dplyr::mutate(overlap = pmax(0, pmin(end_min, bin_end) - pmax(start_min, bin_start))) |>
    dplyr::filter(overlap > 0)
  
  phase_minutes_fb <- dplyr::bind_rows(
    phase_iv_fb |> dplyr::transmute(
      fb_match_id, phase,
      game_state = dplyr::case_when(home_diff > 0 ~ "Winning", home_diff < 0 ~ "Losing", TRUE ~ "Drawing"),
      minutes = overlap
    ),
    phase_iv_fb |> dplyr::transmute(
      fb_match_id, phase,
      game_state = dplyr::case_when(home_diff < 0 ~ "Winning", home_diff > 0 ~ "Losing", TRUE ~ "Drawing"),
      minutes = overlap
    )
  )
  
  phase_shots_fb <- fb_timeline |>
    dplyr::filter(!is_own_goal) |>
    dplyr::mutate(
      phase = factor(
        dplyr::case_when(
          half == 1L & t_min <= 15 ~ "1–15",
          half == 1L & t_min <= 30 ~ "16–30",
          half == 1L               ~ "31–45+",
          half == 2L & t_min <= 60 ~ "46–60",
          half == 2L & t_min <= 75 ~ "61–75",
          TRUE                     ~ "76–90+"
        ),
        levels = phase_levels
      )
    )
  
  phase_summary_fb <- phase_minutes_fb |>
    dplyr::group_by(phase, game_state) |>
    dplyr::summarise(minutes = sum(minutes), .groups = "drop") |>
    dplyr::left_join(
      phase_shots_fb |>
        dplyr::group_by(phase, game_state) |>
        dplyr::summarise(
          shots      = dplyr::n(),
          total_xg   = sum(xg, na.rm = TRUE),
          total_npxg = sum(dplyr::if_else(dplyr::coalesce(is_penalty, FALSE), 0, xg), na.rm = TRUE),
          mean_dist  = mean(distance, na.rm = TRUE),
          .groups    = "drop"
        ),
      by = c("phase", "game_state")
    ) |>
    dplyr::mutate(
      game_state   = factor(game_state, levels = c("Winning", "Drawing", "Losing")),
      shots_per_90 = (shots / minutes) * 90,
      npxg_per_90  = (total_npxg / minutes) * 90,
      xg_per_90    = (total_xg / minutes) * 90,
      npxg_per_shot = total_npxg / shots,
      xg_per_shot  = total_xg / shots
    )
  
  # Match-level FBref overall game-state summary for cross-provider validation
  fb_state_summary <- phase_minutes_fb |>
    dplyr::group_by(game_state) |>
    dplyr::summarise(minutes = sum(minutes), .groups = "drop") |>
    dplyr::left_join(
      phase_shots_fb |>
        dplyr::group_by(game_state) |>
        dplyr::summarise(
          shots      = dplyr::n(),
          total_xg   = sum(xg, na.rm = TRUE),
          total_npxg = sum(dplyr::if_else(dplyr::coalesce(is_penalty, FALSE), 0, xg), na.rm = TRUE),
          mean_dist  = mean(distance, na.rm = TRUE),
          .groups    = "drop"
        ),
      by = "game_state"
    ) |>
    dplyr::mutate(
      game_state    = factor(game_state, levels = c("Winning", "Drawing", "Losing")),
      shots_per_90  = (shots / minutes) * 90,
      xg_per_90     = (total_xg / minutes) * 90,
      npxg_per_90   = (total_npxg / minutes) * 90,
      npxg_per_shot = total_npxg / shots
    )
  
  list(
    fb_shots_clean   = fb_shots_clean,
    fb_timeline      = fb_timeline,
    fb_score_check   = fb_score_check,
    phase_minutes_fb = phase_minutes_fb,
    phase_shots_fb   = phase_shots_fb,
    phase_summary_fb = phase_summary_fb,
    fb_state_summary = fb_state_summary
  )
}

#' Match-clustered bootstrap (resamples whole matches with replacement)
#' Preserves within-match dependence between home/away shots and game-state intervals.
#' @param shots_sq5 Output of rebuild_understat_states().
#' @param state_minutes Output state_minutes tibble from compute_understat_minutes().
#' @param B Number of bootstrap resamples (default 2000).
#' @param seed Random seed for reproducibility.
#' @return Tibble of point estimates and 95% match-clustered percentile CIs.
run_match_cluster_bootstrap <- function(shots_sq5, state_minutes, B = 2000L, seed = 9750L) {
  set.seed(seed)
  
  m_mins <- state_minutes |>
    dplyr::group_by(match_id, game_state) |>
    dplyr::summarise(minutes = sum(minutes), .groups = "drop")
  
  m_shots <- shots_sq5 |>
    dplyr::filter(!is_own_goal) |>
    dplyr::group_by(match_id, game_state) |>
    dplyr::summarise(
      shots = dplyr::n(),
      xg    = sum(xG, na.rm = TRUE),
      npxg  = sum(dplyr::if_else(is_penalty, 0, xG), na.rm = TRUE),
      .groups = "drop"
    )
  
  match_ids <- sort(unique(state_minutes$match_id))
  grid <- tidyr::crossing(
    match_id   = match_ids,
    game_state = factor(c("Winning", "Drawing", "Losing"), levels = c("Winning", "Drawing", "Losing"))
  ) |>
    dplyr::left_join(m_mins,  by = c("match_id", "game_state")) |>
    dplyr::left_join(m_shots, by = c("match_id", "game_state")) |>
    dplyr::mutate(dplyr::across(c(minutes, shots, xg, npxg), ~ tidyr::replace_na(.x, 0)))
  
  wide <- grid |>
    tidyr::pivot_wider(names_from = game_state, values_from = c(minutes, shots, xg, npxg))
  
  mat <- as.matrix(wide |> dplyr::select(-match_id))
  n_m <- nrow(mat)
  
  calc_stats <- function(s) {
    sh_w <- (s["shots_Winning"] / s["minutes_Winning"]) * 90
    sh_d <- (s["shots_Drawing"] / s["minutes_Drawing"]) * 90
    sh_l <- (s["shots_Losing"]  / s["minutes_Losing"])  * 90
    
    q_w  <- s["npxg_Winning"] / s["shots_Winning"]
    q_d  <- s["npxg_Drawing"] / s["shots_Drawing"]
    q_l  <- s["npxg_Losing"]  / s["shots_Losing"]
    
    np_w <- (s["npxg_Winning"] / s["minutes_Winning"]) * 90
    np_d <- (s["npxg_Drawing"] / s["minutes_Drawing"]) * 90
    np_l <- (s["npxg_Losing"]  / s["minutes_Losing"])  * 90
    
    c(
      `Shots/90 (Losing - Winning)`     = unname(sh_l - sh_w),
      `Shots/90 (Losing - Drawing)`     = unname(sh_l - sh_d),
      `npxG/Shot (Losing - Winning)`    = unname(q_l  - q_w),
      `npxG/Shot (Losing - Drawing)`    = unname(q_l  - q_d),
      `npxG/90 (Losing - Winning)`      = unname(np_l - np_w),
      `npxG/90 (Losing - Drawing)`      = unname(np_l - np_d)
    )
  }
  
  obs <- calc_stats(colSums(mat))
  boot_mat <- matrix(NA_real_, nrow = B, ncol = length(obs))
  colnames(boot_mat) <- names(obs)
  
  for (b in seq_len(B)) {
    idx <- sample.int(n_m, n_m, replace = TRUE)
    boot_mat[b, ] <- calc_stats(colSums(mat[idx, , drop = FALSE]))
  }
  
  tibble::tibble(
    contrast = names(obs),
    estimate = as.numeric(obs),
    ci_low   = apply(boot_mat, 2, stats::quantile, probs = 0.025),
    ci_high  = apply(boot_mat, 2, stats::quantile, probs = 0.975),
    boot_se  = apply(boot_mat, 2, stats::sd)
  )
}

#' Match-clustered bootstrap CIs for the 15-minute FBref phase curves
#' @param phase_minutes_fb Match-phase minutes tibble from build_fbref_phase_data().
#' @param phase_shots_fb Match-phase shots tibble from build_fbref_phase_data().
#' @param B Number of bootstrap resamples (default 1000).
#' @param seed Random seed.
#' @return Tibble with phase, game_state, ci_low, ci_high for npxG/90.
bootstrap_fb_phases <- function(phase_minutes_fb, phase_shots_fb, B = 1000L, seed = 9750L) {
  set.seed(seed)
  
  m_min <- phase_minutes_fb |>
    dplyr::group_by(fb_match_id, phase, game_state) |>
    dplyr::summarise(minutes = sum(minutes), .groups = "drop")
  
  m_npxg <- phase_shots_fb |>
    dplyr::group_by(fb_match_id, phase, game_state) |>
    dplyr::summarise(
      npxg = sum(dplyr::if_else(dplyr::coalesce(is_penalty, FALSE), 0, xg), na.rm = TRUE),
      .groups = "drop"
    )
  
  mids <- sort(unique(phase_minutes_fb$fb_match_id))
  combos <- tidyr::crossing(
    phase      = levels(phase_minutes_fb$phase),
    game_state = c("Winning", "Drawing", "Losing")
  ) |>
    dplyr::mutate(key = paste(phase, game_state, sep = "__"))
  
  full_m <- tidyr::crossing(fb_match_id = mids, combos) |>
    dplyr::left_join(m_min,  by = c("fb_match_id", "phase", "game_state")) |>
    dplyr::left_join(m_npxg, by = c("fb_match_id", "phase", "game_state")) |>
    dplyr::mutate(
      minutes = tidyr::replace_na(minutes, 0),
      npxg    = tidyr::replace_na(npxg, 0)
    )
  
  min_mat  <- full_m |> dplyr::select(fb_match_id, key, minutes) |>
    tidyr::pivot_wider(names_from = key, values_from = minutes) |>
    dplyr::select(-fb_match_id) |> as.matrix()
  npxg_mat <- full_m |> dplyr::select(fb_match_id, key, npxg) |>
    tidyr::pivot_wider(names_from = key, values_from = npxg) |>
    dplyr::select(-fb_match_id) |> as.matrix()
  
  n_m <- nrow(min_mat)
  boot_rates <- matrix(NA_real_, nrow = B, ncol = ncol(min_mat))
  colnames(boot_rates) <- colnames(min_mat)
  
  for (b in seq_len(B)) {
    idx <- sample.int(n_m, n_m, replace = TRUE)
    boot_rates[b, ] <- (colSums(npxg_mat[idx, , drop = FALSE]) /
                          colSums(min_mat[idx, , drop = FALSE])) * 90
  }
  
  tibble::tibble(
    key     = colnames(boot_rates),
    ci_low  = apply(boot_rates, 2, stats::quantile, probs = 0.025, na.rm = TRUE),
    ci_high = apply(boot_rates, 2, stats::quantile, probs = 0.975, na.rm = TRUE)
  ) |>
    tidyr::separate(key, into = c("phase", "game_state"), sep = "__") |>
    dplyr::mutate(
      phase      = factor(phase, levels = levels(phase_minutes_fb$phase)),
      game_state = factor(game_state, levels = c("Winning", "Drawing", "Losing"))
    )
}

#' Within-team paired permutation test (random sign-flip) + paired bootstrap CI
#' @param diffs Numeric vector of within-team paired differences (n = 80 team-seasons).
#' @param B_perm Number of sign-flip permutations (default 5000).
#' @param B_boot Number of bootstrap resamples (default 2000).
#' @param seed Random seed.
#' @return One-row tibble with mean_diff, sd_diff, cohens_d, ci_low, ci_high, p_perm.
run_paired_permutation <- function(diffs, B_perm = 5000L, B_boot = 2000L, seed = 9750L) {
  set.seed(seed)
  diffs <- diffs[!is.na(diffs)]
  n <- length(diffs)
  obs_mean <- mean(diffs)
  obs_sd   <- stats::sd(diffs)
  
  # Exact sign-flip permutation distribution under H0: symmetric around 0
  signs <- matrix(sample(c(-1, 1), size = n * B_perm, replace = TRUE), nrow = n, ncol = B_perm)
  perm_means <- colMeans(signs * diffs)
  p_val <- (sum(abs(perm_means) >= abs(obs_mean)) + 1) / (B_perm + 1)
  
  # Paired bootstrap CI
  boot_means <- replicate(B_boot, mean(sample(diffs, size = n, replace = TRUE)))
  ci <- stats::quantile(boot_means, probs = c(0.025, 0.975))
  
  tibble::tibble(
    n_team_seasons = n,
    mean_diff      = obs_mean,
    sd_diff        = obs_sd,
    cohens_d       = obs_mean / obs_sd,
    ci_low         = unname(ci[1]),
    ci_high        = unname(ci[2]),
    p_perm         = p_val
  )
}