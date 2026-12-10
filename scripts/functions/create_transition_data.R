create_transition_data <- function(created_data) {
  # Create full game transition probabilities
  #
  # Constructs transition probabilities from pitch-level state data,
  # accounting for inning endings, walkoffs, and extra-inning ghost runners.
  #
  # @param state_data Tibble returned by create_state_space().
  # @return Tibble of pre-states, post-states, and transition probabilities.
  
  
  state_data <- created_data |>
    mutate(
      # comparing Top and Bot state element between each state
      half_end = str_sub(red_state_pre, 1, 3) != str_sub(red_state_post, 1, 3) |
        red_state_post %in% c("win_home", "win_away"),
      # observed runs scored at each state
      runs   = (post_home_score + post_away_score) - (home_score + away_score),
      # runners in pre state
      r_pre  = runner_1b + runner_2b + runner_3b,
      # counts "1": number of base runners in post state
      r_post = str_count(str_extract(red_state_post, "\\[[01]{3}\\]"), "1"),
      # extract post state outs
      o_post = as.numeric(str_extract(red_state_post, "(?<=home|away)\\d")),
      pa_end = !is.na(events),
      # gap = 0: test if state transition is possible
      gap    = (r_pre + pa_end) - (r_post + (o_post - outs) + runs)
    ) |>
    # keep half-inning/game endings (the check doesn't apply), drop only true glitches
    # removes 39 states
    filter(half_end | gap == 0)
  
  # creating reduced state transitions
  # handles inning ending states that don't end the game --> go to start of next inning
  # calculate reduced state trans probabilities, include runs for inning ending trans w/ multiple runs
  # remove walkoffs (don't make up a lot of the transition data)
  red_trans <- state_data |>
    mutate(
      runs = (post_home_score + post_away_score) - (home_score + away_score),
      walkoff = str_detect(red_state_pre, "^Bot") & red_state_post == "win_home"
    ) |>
    filter(!walkoff, !is.na(red_state_post)) |>
    mutate(
      red_state_post = case_when(
        str_detect(red_state_pre, "^Top") &
          (red_state_post == "win_home" | str_detect(red_state_post, "^Bot")) ~ "END_TOP",
        str_detect(red_state_pre, "^Bot") &
          (red_state_post == "win_away" | str_detect(red_state_post, "^Top")) ~ "END_BOT",
        TRUE ~ red_state_post
      )
    ) |>
    count(red_state_pre, red_state_post, runs) |>
    group_by(red_state_pre) |>
    mutate(p = n / sum(n)) |>
    ungroup()
  
  # handling ghost runner function
  ghost <- function(inn) if_else(inn >= 10, "010", "000")
  
  # foundation for the full state transitions, remove pre states where home team already won
  grid <- expand_grid(inning = 1:10, score_diff = -9:9,
                      red_state_pre = unique(red_trans$red_state_pre)) |>
    filter(!(str_detect(red_state_pre, "^Bot") & inning >= 9 & score_diff > 0))
  
  # include reduced post states to all possible pre states
  # using runs on event, infer the next inning and score diff
  # create the post states: terminal states based on inning and score, ghost logic for extra innings
  expanded <- grid |>
    inner_join(red_trans, by = "red_state_pre", relationship = "many-to-many") |>
    mutate(
      is_bot      = str_detect(red_state_pre, "^Bot"),
      next_score  = pmin(pmax(score_diff + if_else(is_bot, runs, -runs), -9), 9),  # cap, or posts fall off the grid
      next_inning = if_else(red_state_post == "END_BOT", pmin(inning + 1, 10), inning),
      state_pre   = paste0(inning, "_", score_diff, "_", red_state_pre),
      state_post  = case_when(
        # home takes the lead at any point in the bottom of 9+
        is_bot & inning >= 9 & next_score > 0 ~ "win_home",
        # top of 9+ ends with home ahead, so no bottom half
        red_state_post == "END_TOP" & inning >= 9 & next_score > 0 ~ "win_home",
        # bottom of 9+ ends with home behind
        red_state_post == "END_BOT" & inning >= 9 & next_score < 0 ~ "win_away",
        # game ending states accounted for
        # next half starts, ghost runner from inning 10 on
        red_state_post == "END_TOP" ~ paste0(next_inning, "_", next_score, "_Bothome0_00[", ghost(next_inning), "]"),
        red_state_post == "END_BOT" ~ paste0(next_inning, "_", next_score, "_Topaway0_00[", ghost(next_inning), "]"),
        TRUE ~ paste0(next_inning, "_", next_score, "_", red_state_post)
      ) 
    )
  
  # sum probabilities to 1 since these pairs lead to the same post state (multiple inning ending events)
  transition_data <- expanded |>
    group_by(state_pre, state_post) |>
    # pairs of the same states that lead to end-of-inning through different events
    # some weird "gap" events: where runner seemingly disappears or appears
    summarize(prob = sum(p), .groups = "drop")
  
  transition_data
}