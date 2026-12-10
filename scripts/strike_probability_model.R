library(tidyverse)
library(xgboost)
library(caret)
library(ggplot2)

source("functions/featurize_raw_data.R")
source("functions/called_strike_model_eval.R")
source("functions/tune_called_strike_model.R")
source("functions/create_strike_predictions.R")

# using only 2026 data due to strikes being tracked differently from previous seasons
pitch_data_26 <- read_csv("data_26.csv")

challenge_data <- featurize_raw_data(pitch_data_26)

# xgboost data set-up-----------------------------------------------------------
set.seed(67)
games <- challenge_data |>
  distinct(game_id) |>
  mutate(
    set = sample(
      c("train", "validation", "test"),
      size = n(),
      replace = TRUE,
      prob = c(0.70, 0.15, 0.15)
    )
  )


xg_data <- challenge_data |>
  select(
    label = called_strike,
    game_id,
    # per-bin strike rate (some leakage when used on its own)
    #strike_rate, 
    # to get more representive perception, replace these 4 with bin_x, bin_z
    # (accuracy suffers 2%)
    bin_x,
    bin_z,
    strike_zone_bottom,
    strike_zone_top,
    # hold off on including location
    balls,
    strikes, 
    bat_side,
    pitch_hand,
    # movement
    pfx_x,
    pfx_z,
    extension,
    release_spin_rate,
    release_speed,
    prev_call,
    # extra trajectory features
    ax, ay, az, vx0, vy0, vz0
  )

# named list: train / validation / test
split_data <- xg_data |>
  left_join(games, by = "game_id") |>
  split(~ set)

# fit one-hot encoding on train only
dummy <- caret::dummyVars(~ ., data = select(split_data$train, -label, -game_id, -set))

# DMatrix for every set the same way
dmats <- map(split_data, \(d) xgb.DMatrix(
  data  = predict(dummy, newdata = select(d, -label, -game_id, -set)),
  label = d$label
))

model_1 <- called_strike_model_eval(dmats)
model_1$confusion_matrix
model_1$shap_plot
model_1$pred_hist

# model tuning------------------------------------------------------------------
tuning_grid <- list(
  max_depth        = c(4, 6, 8),        # number of features can interact in one split path
  min_child_weight = c(5, 20, 50),      # minimum evidence per leaf
  eta              = c(0.05, 0.1, 0.2)  #learning rate
)

tuning <- tune_called_strike_model(dmats, tuning_grid)
tuning$results # all results
tuning$best_params # params to use for final predictions
# max_depth: 6, min_child_weight: 20, eta: 0.1
best_params <- list(
  max_depth        = 6,
  min_child_weight = 20,
  eta              = 0.1
)

# create full-season predictions------------------------------------------------
xg_preds <- create_strike_predictions(
  xg_data,
  params  = tuning$best_params,
  nrounds = tuning$results$best_iter[1]
)

# checks: every pitch predicted, rows still line up with challenge_data
stopifnot(
  nrow(xg_preds) == nrow(challenge_data),
  !anyNA(xg_preds$pred_strike_prob),
  identical(xg_preds$game_id, challenge_data$game_id),
  identical(xg_preds$label, challenge_data$called_strike)
)

# ALL data with strike predictions
challenge_preds <- challenge_data |>
  mutate(
    fold             = xg_preds$fold,
    pred_strike_prob = xg_preds$pred_strike_prob
  )

# out-of-fold performance per fold (should be similar across folds)
challenge_preds |>
  group_by(fold) |>
  summarize(
    n_pitches = n(),
    logloss   = -mean(called_strike * log(pred_strike_prob) +
                        (1 - called_strike) * log(1 - pred_strike_prob)),
    accuracy  = mean((pred_strike_prob >= 0.5) == called_strike),
    .groups = "drop"
  )

# visualization to check for reasonable predictions based on location
challenge_preds |>
  mutate(
    bin_x = round(plate_x / 0.05) * 0.05,
    bin_z = round(norm_z / 0.03) * 0.03
  ) |>
  group_by(bin_x, bin_z) |>
  summarize(
    n_pitches   = n(),
    strike_prob = mean(pred_strike_prob),
    .groups = "drop"
  ) |>
  filter(n_pitches >= 20) |>
  ggplot(aes(bin_x, bin_z, fill = strike_prob)) +
  geom_tile() +
  # rulebook zone: plate edge + ball radius, normalized top/bottom
  annotate("rect", xmin = -0.83, xmax = 0.83, ymin = 0, ymax = 1,
           fill = NA, color = "black", linewidth = 1) +
  scale_fill_gradient(low = "white", high = "red", limits = c(0, 1),
                      name = "Strike\nprobability") +
  coord_cartesian(xlim = c(-1.75, 1.75), ylim = c(-0.75, 1.75)) +
  labs(
    title = "Predicted called-strike probability",
    subtitle = "Catcher's view, all 2026 out-of-fold predictions",
    x = "Horizontal location (ft)",
    y = "Normalized height (0 = zone bottom, 1 = zone top)"
  ) +
  theme_minimal()

# Calibration check
calibration <- challenge_preds |>
  mutate(pred_bin = cut(pred_strike_prob, breaks = seq(0, 1, 0.1), include.lowest = TRUE)) |>
  group_by(pred_bin) |>
  summarize(
    n_pitches     = n(),
    mean_pred     = mean(pred_strike_prob),
    observed_rate = mean(called_strike),
    se            = sqrt(observed_rate * (1 - observed_rate) / n_pitches),
    .groups = "drop"
  ) |>
  mutate(gap = observed_rate - mean_pred)

# overall: well-calibrated at the ends (most pitches), some noise in the middle
calibration
