tune_called_strike_model <- function(dmats, grid, nrounds = 2000, early_stopping_rounds = 25) {
  
  # purpose: select hyperparameters for the xgboost called-strike model by fitting every
  # combination in `grid` and ranking them by validation logloss (test set is not used)
  #
  # @param dmats Named list of DMatrix objects; only train and validation are used here
  # @param grid Named list of values to try
  # @param nrounds Maximum number of boosting rounds (trees) per fit
  # @param early_stopping_rounds Patience for early stopping
  #
  # @return List with every combination with its best round, train and validation
  #   logloss, sorted best first and `best_params`, the selected hyperparameters
  
  # every combination of the values in `grid`
  combos <- expand_grid(!!!grid)
  
  results <- pmap_dfr(combos, \(...) {
    hp <- list(...)
    
    model <- xgb.train(
      params = c(list(objective = "binary:logistic", eval_metric = "logloss"), hp),
      data = dmats$train,
      nrounds = nrounds,
      watchlist = list(train = dmats$train, validation = dmats$validation),
      early_stopping_rounds = early_stopping_rounds,
      verbose = 0
    )
    
    log  <- model$evaluation_log
    best <- which.min(log$validation_logloss)
    
    message(sprintf("%s -> valid logloss %.5f (%d rounds)",
                    paste(names(hp), hp, sep = "=", collapse = ", "),
                    log$validation_logloss[best], best))
    
    as_tibble(hp) |>
      mutate(
        best_iter     = best,
        train_logloss = log$train_logloss[best],
        valid_logloss = log$validation_logloss[best],
        hit_cap       = best == nrounds
      )
  }) |>
    arrange(valid_logloss)
  
  if (any(results$hit_cap)) {
    warning("Some fits reached nrounds before early stopping; consider raising nrounds.")
  }
  
  list(
    results     = results,
    best_params = as.list(select(results[1, ], all_of(names(grid))))
  )
}