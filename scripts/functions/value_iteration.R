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