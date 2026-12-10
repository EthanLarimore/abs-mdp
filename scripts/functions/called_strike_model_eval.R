called_strike_model_eval <- function(dmats,
                                     params = list(eta = 0.2, max_depth = 4, min_child_weight = 5)) {
  
  # purpose: fit a gradient-boosting model to predict called strikes and evaluate it on
  # held-out test pitches. With default params this is the untuned first-pass model;
  # pass tuning$best_params to evaluate the tuned model on the same test set.
  #
  # @param dmats Named list of DMatrix objects: train, validation, and test
  # @param params Hyperparameters for xgboost (objective and eval metric are set internally)
  #
  # @return List with the model, test predictions, confusion matrix, diagnostics table,
  #   SHAP feature importance (table and plot), and a histogram of predictions
  #   (expect a bimodal shape: most pitches are clear balls or clear strikes)
  
  model <- xgb.train(
    params = c(list(objective = "binary:logistic", eval_metric = "logloss"), params),
    data = dmats$train,
    nrounds = 1000,
    watchlist = list(train = dmats$train, validation = dmats$validation),
    early_stopping_rounds = 25,
    verbose = 0
  )
  
  # test predictions (labels come straight from DMatrix)
  preds <- tibble(
    label      = getinfo(dmats$test, "label"),
    pred_prob  = predict(model, dmats$test),
    pred_class = as.integer(pred_prob >= 0.5)
  )
  
  cm <- confusionMatrix(
    factor(preds$pred_class, levels = c(0, 1)),
    factor(preds$label, levels = c(0, 1)),
    positive = "1"
  )
  
  diagnostics <- bind_rows(enframe(cm$overall), enframe(cm$byClass)) |>
    rename(metric = name) |>
    mutate(value = round(value, 4))
  
  # SHAP: average absolute contribution of each feature (log-odds)
  shap <- predict(model, dmats$test, predcontrib = TRUE)
  shap <- shap[, !colnames(shap) %in% c("BIAS", "(Intercept)")]
  
  shap_importance <- tibble(
    feature       = colnames(shap),
    mean_abs_shap = colMeans(abs(shap))
  ) |>
    arrange(desc(mean_abs_shap))
  
  shap_plot <- ggplot(shap_importance,
                      aes(mean_abs_shap, fct_reorder(feature, mean_abs_shap))) +
    geom_col(fill = "dodgerblue") +
    labs(x = "Mean |SHAP| (log-odds)", y = NULL, title = "SHAP feature importance") +
    theme_minimal()
  
  # distribution of predicted probabilities
  pred_hist <- ggplot(preds, aes(pred_prob)) +
    geom_histogram(binwidth = 0.05, boundary = 0, fill = "dodgerblue", color = "white") +
    coord_cartesian(xlim = c(0, 1)) +
    labs(x = "Predicted strike probability", y = "Pitches", title = "Distribution of model predictions") +
    theme_minimal()
  
  list(
    model            = model,
    preds            = preds,
    confusion_matrix = cm,
    diagnostics      = diagnostics,
    shap_importance  = shap_importance,
    shap_plot        = shap_plot,
    pred_hist        = pred_hist
  )
}
