create_state_space <- function(data) {
  # Create pitch-level pre- and post-game states
  #
  # Constructs a state-space representation for every pitch in a
  # pitch-by-pitch dataset. States include inning, score differential,
  # half-inning, outs, count, and runners on base.
  #
  # Extra innings are capped at inning 10, and score differentials
  # are bounded between -9 and 9. Incomplete games are excluded.
  # The function also identifies terminal home-win and away-win states.
  #
  # @param data A pitch-level data frame containing game, inning,
  #   score, count, runner, and event information.
  #
  # @return Original data with additional variables describing
  #   pre- and post-pitch full and reduced game states.
  
  df <- data |>
    # incomplete games
    filter(!game_id %in% c(823490, 824807)) |>
    arrange(game_id, event_index, pitch_number) |>
    group_by(game_id) |>
    # initialize each element of state
    mutate(
      # INNING is a column, all extra innings treated the same
      inning = pmin(inning, 10),
      # TOP/BOTTOM: inning_topbot
      # OUTS: out is a column
      # BALLS: balls is an column
      # STRIKES: strikes is a column
      # RUNNERS STATE:
      runner_1b = ifelse(!is.na(pre_runner_1b_id), 1, 0),
      runner_2b = ifelse(!is.na(pre_runner_2b_id), 1, 0),
      runner_3b = ifelse(!is.na(pre_runner_3b_id), 1, 0),
      runners_state = paste(runner_1b, runner_2b, runner_3b, sep = ""),
      # SCORE DIFF: cutoff of -9, 9 from home-team perspective
      score_diff = pmin(pmax(home_score - away_score, -9), 9),
      # HOMEAWAY:
      home_away = ifelse(half_inning == "top", "away", "home"),
    ) |>
    # grouped by game_id
    mutate(
      state_pre = paste0(inning, "_", score_diff, "_", inning_topbot, 
                         home_away, outs, "_", balls, strikes,
                         "[", runners_state, "]"),
      state_post = lead(state_pre, 1),
      state_post = case_when(
        # goes through these conditions IN ORDER
        !is.na(state_post) ~ state_post,
        (post_home_score - post_away_score) > 0 ~ "win_home",
        (post_home_score - post_away_score) < 0 ~ "win_away"
      ),
      red_state_pre = paste0(inning_topbot, home_away, outs, "_", balls, strikes,
                             "[", runners_state, "]"),
      red_state_post = lead(red_state_pre, 1),
      red_state_post = case_when(
        # goes through these conditions IN ORDER
        !is.na(red_state_post) ~ red_state_post,
        (post_home_score - post_away_score) > 0 ~ "win_home",
        (post_home_score - post_away_score) < 0 ~ "win_away"
      )
    ) |>
    # handle_reduced_states() |>
    ungroup()
  
  return(df)
}