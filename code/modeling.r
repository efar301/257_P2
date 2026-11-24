library(GauPro)

set.seed(67)

home_data = read.csv("257_P2/data/home.csv")
away_data = read.csv("257_P2/data/away.csv")

# get player position from t0 to tn
get_player_positions = function(data, player, t0, tn, ball = FALSE) {
	condition = data$player == player | (ball & data$player == "Ball")
	rows = data[
		data$time >= t0 - 0.0001 & data$time < tn + 0.0001 & condition,
	]

	return(rows)
}

# get player position from t0 to tn and hide positions between ts and te
get_masked_player_positions = function(
	data,
	player,
	t0,
	tn,
	ts,
	te,
	ball = FALSE
) {
	condition = data$player == player | (ball & data$player == "Ball")
	rows = data[
		data$time >= t0 - 0.0001 & data$time < tn + 0.0001 & condition,
	]
	rows = rows[rows$time < ts | rows$time > te, ]

	return(rows)
}

# print(get_player_positions(home_data, "Player1", 0, 1, 0.5, 0.75))

player_data = get_player_positions(home_data, "Player1", 0, 1)

covariates = matrix(c(player_data$x, player_data$y), ncol = 2)
