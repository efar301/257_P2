library(ggplot2)
library(ggpubr)

home_data = read.csv("257_P2/data/home.csv")
away_data = read.csv("257_P2/data/away.csv")


# gives single player position on actual field scale since x and y are
# between 0 and 1 in the data
# the field is 105 x 68 (i think x is len but not sure)
get_single_pos = function(player, data, time) {
	row = which(data$player == player & abs(data$time - time) < 1e-8)
	return(c(x = data$x[row] * 105, y = data$y[row] * 68))
}

loc = get_single_pos("Player25", away_data, 0.04)


# plot all players on field at time = t
# have no clue how to add a field image so we can use our imaginations
plot_positions = function(home, away, time) {
	home = home[abs(home$time - time) < 1e-8, ]
	away = away[abs(away$time - time) < 1e-8, ]
	ball = home[home$player == "Ball", ]
	home = home[home$player != "Ball", ]
	away = away[away$player != "Ball", ]

	plot = ggplot() +
		geom_point(
			data = home,
			aes(x = x * 105, y = y * 68),
			size = 3,
			color = "blue",
			na.rm = TRUE
		) +
		geom_point(
			data = away,
			aes(x = x * 105, y = y * 68),
			size = 3,
			color = "red",
			na.rm = TRUE
		) +
		geom_point(
			data = ball,
			aes(x = x * 105, y = y * 68),
			size = 3,
			color = "black",
			na.rm = TRUE
		) +
		geom_text(
			data = home,
			aes(x = x * 105, y = y * 68, label = player),
			vjust = 2,
			size = 2,
			color = "blue",
			na.rm = TRUE
		) +
		geom_text(
			data = away,
			aes(x = x * 105, y = y * 68, label = player),
			vjust = 2,
			size = 2,
			color = "red",
			na.rm = TRUE
		) +
		labs(
			title = paste("Player Positions at t =", time),
			x = "x coord",
			y = "y coord"
		) +
		theme_minimal() +
		coord_fixed(xlim = c(0, 105), ylim = c(0, 68))

	return(plot)
}

print(plot_positions(home_data, away_data, 0.04))
