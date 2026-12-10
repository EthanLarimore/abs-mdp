featurize_raw_data <- function(data, half_plate = 0.71, ball_r = 0.12, ball_d = 0.24) {
  
  # purpose: create response variable (called_strike), along with key features for strike probability
  #
  # @param data Pitch tracking data from 1 MLB season
  # @param half_plate Half the width of home plate in feet (17 in / 2)
  # @param ball_r Baseball radius in feet; a pitch is a strike if any part of the ball touches the zone
  # @param ball_d Baseball diameter in feet; width of the shadow band around the zone
  #
  # @return A tibble of pitch tracking data with new features and response
  
  data |>
    filter(
      description %in% c("ball", "called_strike")
    ) |>
    mutate(
      called_strike = ifelse(description == "called_strike", 1, 0),
      # zone-based strike call
      zone_is_strike = ifelse(zone %in% 1:9, 1, 0),
      # rulebook strike: ball touches the zone (zone edges extended by one ball radius)
      is_strike = ifelse(
        abs(plate_x) < half_plate + ball_r &
          plate_z <  strike_zone_top    + ball_r &
          plate_z >= strike_zone_bottom - ball_r,
        1,
        0
      ),
      # normalized height: pitch's distance from zone bottom as a share of zone height
      # 0 = zone bottom, 1 = zone top, 0.5 = middle for every batter regardless of height
      norm_z = (plate_z - strike_zone_bottom) / (strike_zone_top - strike_zone_bottom),
      # shadow region: strike zone extended by one ball diameter on every side
      in_shadow = abs(plate_x) < half_plate + ball_d &
        plate_z <  strike_zone_top    + ball_d &
        plate_z >= strike_zone_bottom - ball_d
    ) |>
    # drop pitches missing location or zone data
    filter(
      !is.na(is_strike),
      !is.na(called_strike)
    ) |>
    # new feature: location deciles, computed only among shadow-region pitches
    group_by(in_shadow) |>
    mutate(
      bin_x = if_else(in_shadow, ntile(plate_x, 10), NA_integer_),
      bin_z = if_else(in_shadow, ntile(norm_z, 10), NA_integer_)
    ) |>
    ungroup() |>
    mutate(
      bin_id = factor(if_else(in_shadow, paste0("x", bin_x, "_z", bin_z), "outside"))
    ) |>
    # new feature: called strike rate per bin
    # NOTE: uses all of 2026, so it leaks labels if used as a model feature
    group_by(bin_id) |>
    mutate(
      strike_rate = mean(called_strike)
    ) |>
    ungroup() |>
    # new feature: previous call
    # computed after filtering, so this is the previous TAKEN pitch in the at-bat
    arrange(game_id, at_bat_number, pitch_number) |>
    group_by(game_id, at_bat_number) |>
    mutate(
      prev_call = lag(called_strike)   # NA for the first taken pitch of each at-bat
    ) |>
    ungroup()
}