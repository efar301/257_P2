library(dplyr)
library(tidyr)

# i fucking hate how the data is organized so this makes the observations in the form
# [period, frame, time, player, x, y] 
reshape_tracking_data = function(data) {
  x_cols = seq.int(4, ncol(data) - 1, by = 2)
  entities = names(data)[x_cols]
  names(data)[x_cols] = paste0(entities, "_x")
  names(data)[x_cols + 1] = paste0(entities, "_y")

  data %>%
    rename(period = Period, frame = Frame, time = Time..s.) %>%
    pivot_longer(
      cols = -c(period, frame, time),
      names_to = c("player", ".value"),
      names_pattern = "(.+)_(x|y)"
    ) %>%
    select(period, frame, time, player, x, y)
}

away_player_data = reshape_tracking_data(read.csv(
  "257_P2/data/Sample_Game_1_RawTrackingData_Away_Team.csv", skip = 2
))
home_player_data = reshape_tracking_data(read.csv(
  "257_P2/data/Sample_Game_1_RawTrackingData_Home_Team.csv", skip = 2
))

write.csv(away_player_data, "257_P2/data/away.csv", row.names = FALSE)
write.csv(home_player_data, "257_P2/data/home.csv", row.names = FALSE)
