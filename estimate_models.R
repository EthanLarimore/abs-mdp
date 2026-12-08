library(tidyverse)
library(Matrix)
library(scales)
library(sabRmetrics)

# load pitch-level data
# data_26 <- sabRmetrics::download_baseballsavant(
#   start_date = "2026-03-25",
#   end_date = "2026-9-28"
# )
# write.csv(data_26, "data_26.csv", row.names = FALSE)

data_26 <- read_csv("data_26.csv")

# helper function:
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

state_data <- create_state_space(data_26)
transition_data <- create_transition_data(state_data)

# checks for transition data
# 1. every row sums to 1
transition_data |> group_by(state_pre) |> summarize(t = sum(prob)) |> pull(t) |> range()

# 2. every post state exists as a pre state (or is terminal) --> should be character 0
setdiff(transition_data$state_post,
        c(transition_data$state_pre, "win_home", "win_away"))

# Value iteration---------------------------------------------------------------
value_iteration <- function(transition_data, threshold = 1e-9, max_iter = 1e5) {
  # Value iteration for the pitch-level MRP (sparse matrix version, converges in seconds)
  #
  # Solves V = P V + b by repeated matrix-vector multiplication, where P
  # holds transition probabilities and b is each state's
  # one-step probability of ending in a home win. Iterates until the largest 
  # change in any state's value falls below threshold.
  #
  # @param transition_data Tibble with columns state_pre, state_post (full state
  #   strings, with "win_home" and "win_away" as terminal post states) and prob.
  #   prob must sum to 1 within each state_pre.
  # @param threshold Tolerance on the max absolute change in value
  #   between iterations.
  # @param max_iter Maximum number of iterations.
  #
  # @return A tibble with columns state_pre and value (home win probability).
  #   Terminal states are not included.
  states <- sort(unique(transition_data$state_pre))
  n      <- length(states)
  idx    <- setNames(seq_len(n), states)
  
  td <- transition_data |>
    mutate(i = unname(idx[state_pre]),
           j = unname(idx[state_post]))   # NA for win_home / win_away
  
  # unmapped non-terminal posts would silently get dropped, so fail loudly
  stopifnot(all(!is.na(td$j) | td$state_post %in% c("win_home", "win_away")))
  
  # transient -> transient transitions
  trans <- td |> filter(!is.na(j))
  P <- sparseMatrix(i = trans$i, j = trans$j, x = trans$prob, dims = c(n, n))
  
  # one-step probability of ending in win_home (terminal value 1; win_away contributes 0)
  b <- numeric(n)
  wins <- td |> filter(state_post == "win_home") |> group_by(i) |> summarize(b = sum(prob))
  b[wins$i] <- wins$b
  
  V <- numeric(n)
  for (k in seq_len(max_iter)) {
    V_new <- as.numeric(P %*% V) + b
    max_delta <- max(abs(V_new - V))
    V <- V_new
    # print every 50
    if (k %% 50 == 0) print(max_delta)
    if (max_delta < threshold) break
  }
  message("converged in ", k, " iterations")
  
  tibble(state_pre = states, value = V)
}

value_data <- value_iteration(transition_data)
write.csv(value_data, "fixed_model_values.csv")



