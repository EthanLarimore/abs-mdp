library(tidyverse)
library(Matrix)
library(scales)
library(sabRmetrics)

source("functions/create_state_space.R")
source("functions/create_transition_data.R")
source("functions/value_iteration.R")

# load pitch-level data
# data_26 <- sabRmetrics::download_baseballsavant(
#   start_date = "2026-03-25",
#   end_date = "2026-9-28"
# )
# write.csv(data_26, "data_26.csv", row.names = FALSE)

data_26 <- read_csv("data_26.csv")

state_data <- create_state_space(data_26)
transition_data <- create_transition_data(state_data)

# checks for transition data
# 1. every row sums to 1
transition_data |> group_by(state_pre) |> summarize(t = sum(prob)) |> pull(t) |> range()

# 2. every post state exists as a pre state (or is terminal) --> should be character 0
setdiff(transition_data$state_post,
        c(transition_data$state_pre, "win_home", "win_away"))

# Value iteration---------------------------------------------------------------

value_data <- value_iteration(transition_data)
write.csv(value_data, "fixed_model_values.csv")

