create_strike_predictions <- function(data, params, nrounds, k = 5, seed = 67) {
  
  # purpose: generate out-of-fold called strike predictions for every pitch in the season
  #
  # @param data Pitch tracking data with label, game_id, and xgboost features (e.g. xg_data)
  # @param params Hyperparameters from tune_called_strike_model (best_params)
  # @param nrounds Exact number of boosting rounds (trees) fit in each fold
  # @param k Number of folds
  # @param seed Random seed for assigning games to folds
  #
  # @return data with two added columns: fold and pred_strike_prob
  
  set.seed(seed)
  folds <- data |>
    distinct(game_id) |>
    mutate(fold = sample(rep_len(1:k, n())))
  
  preds    <- left_join(data, folds, by = "game_id")
  features <- select(preds, -label, -game_id, -fold)
  
  preds$pred_strike_prob <- NA_real_
  
  # train on k - 1 folds, predict the held-out fold, repeat
  for (f in 1:k) {
    in_test <- preds$fold == f
    
    # one-hot encoding fit on training folds only
    dummy  <- caret::dummyVars(~ ., data = features[!in_test, ])
    dtrain <- xgb.DMatrix(predict(dummy, newdata = features[!in_test, ]), label = preds$label[!in_test])
    dtest  <- xgb.DMatrix(predict(dummy, newdata = features[in_test, ]))
    
    model <- xgb.train(
      params  = c(list(objective = "binary:logistic", eval_metric = "logloss"), params),
      data    = dtrain,
      nrounds = nrounds,
      verbose = 0
    )
    
    preds$pred_strike_prob[in_test] <- predict(model, dtest)
    message(sprintf("fold %d/%d done", f, k))
  }
  
  preds
}