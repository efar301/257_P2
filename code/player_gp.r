library(GauPro)
library(ggplot2)

set.seed(67)

home = read.csv("257_P2/data/home.csv")
away = read.csv("257_P2/data/away.csv")

target = "Player2"
all_players = c(
	"Player11",
	"Player1",
	"Player2",
	"Player3",
	"Player4",
	"Player5",
	"Player6",
	"Player7",
	"Player8",
	"Player9",
	"Player10"
)
t0 = 775
tn = 925
ts = 805.84
te = 879.36
# t0 = 1000
# tn = 2200
# ts = 1529.36
# te = 1710.72
il = te - ts
stride = 12
smoothsec = .16
snaptimes = seq(from = ts + (il / 4), to = te - (il / 4), length.out = 4)

fieldx = 105
fieldy = 68

getpositions = function(data, players, t0, tn, ball = FALSE) {
	keep = data$player %in% players | (ball & data$player == "Ball")
	rows = data[
		data$time >= t0 - 0.0001 & data$time < tn + 0.0001 & keep,
	]
	return(rows)
}

widen = function(rows, players) {
	p = rows[
		rows$player %in% players,
		c("player", "frame", "time", "x", "y")
	]
	b = rows[rows$player == "Ball", c("frame", "x", "y")]
	names(b) = c("frame", "ballx", "bally")

	out = merge(p, b, by = "frame")

	out$x = out$x * fieldx
	out$y = out$y * fieldy
	out$ballx = out$ballx * fieldx
	out$bally = out$bally * fieldy

	out = out[order(out$frame, out$player), ]
	return(out)
}

rows = getpositions(home, all_players, t0 - smoothsec, tn, ball = TRUE)
rows = rows[rows$period == 1, ]
truth = widen(rows, all_players)

truth = truth[truth$time >= t0 - 0.0001, ]

wide = tidyr::pivot_wider(
	truth[, c("frame", "time", "player", "x", "y")],
	id_cols = c(frame, time),
	names_from = player,
	values_from = c(x, y),
	names_glue = "{player}_{.value}"
)

wide = dplyr::left_join(
	wide,
	unique(truth[, c("frame", "time", "ballx", "bally")]),
	by = c("frame", "time")
)

other_players = setdiff(all_players, target)

predictors = c(
	paste0(other_players, "_x"),
	paste0(other_players, "_y")
)

responses = paste0(target, c("_x", "_y"))

print(nrow(wide))
wide = wide[complete.cases(wide), ]
print(nrow(wide))
hidden = wide$time >= ts & wide$time <= te

fitpredict = function(ball = TRUE) {
	cols = predictors

	if (ball) {
		cols = c(cols, "ballx", "bally")
	}

	train = wide[
		!hidden & complete.cases(wide[, c(cols, responses)]),
	]
	train = train[seq(1, nrow(train), by = stride), ]

	test = wide[
		hidden & complete.cases(wide[, cols]),
	]

	Xtrain = as.matrix(train[, cols, drop = FALSE])
	Xtest = as.matrix(test[, cols, drop = FALSE])

	Xtrain = scale(Xtrain)

	Xtest = scale(
		Xtest,
		center = attr(Xtrain, "scaled:center"),
		scale = attr(Xtrain, "scaled:scale")
	)

	gpx = gpkm(Xtrain, train[[responses[1]]], kernel = "matern12")
	gpy = gpkm(Xtrain, train[[responses[2]]], kernel = "matern12")

	predx = gpx$pred(Xtest, se.fit = TRUE)
	predy = gpy$pred(Xtest, se.fit = TRUE)

	results = data.frame(
		time = test$time,
		ballx = test$ballx,
		bally = test$bally,
		truex = test[[responses[1]]],
		truey = test[[responses[2]]],
		predx = predx$mean,
		predy = predy$mean,
		sdx = predx$se,
		sdy = predy$se
	)
	results$err = sqrt(
		(results$predx - results$truex)^2 + (results$predy - results$truey)^2
	)
	attr(results, "ntrain") = nrow(train)
	return(results)
}


summarize = function(results, name) {
	data.frame(
		model = name,
		ntrain = attr(results, "ntrain"),
		meanerr = round(mean(results$err), 2),
		maxerr = round(max(results$err), 2),
		rmsex = round(sqrt(mean((results$predx - results$truex)^2)), 2),
		rmsey = round(sqrt(mean((results$predy - results$truey)^2)), 2),
		jumpiness = round(sd(diff(sqrt(results$predx^2 + results$predy^2))), 2),
		coverage95 = paste0(
			round(
				100 *
					mean(
						abs(results$predx - results$truex) <=
							2.498 * results$sdx &
							abs(results$predy - results$truey) <=
								2.498 * results$sdy
					)
			),
			"%"
		)
	)
}

pitchlines = function() {
	circle = data.frame(
		x = fieldx / 2 + 9.15 * cos(seq(0, 2 * pi, length.out = 100)),
		y = fieldy / 2 + 9.15 * sin(seq(0, 2 * pi, length.out = 100))
	)
	boxes = data.frame(
		xmin = c(0, fieldx - 16.5, 0, fieldx - 5.5),
		xmax = c(16.5, fieldx, 5.5, fieldx),
		ymin = c(
			fieldy / 2 - 20.16,
			fieldy / 2 - 20.16,
			fieldy / 2 - 9.16,
			fieldy / 2 - 9.16
		),
		ymax = c(
			fieldy / 2 + 20.16,
			fieldy / 2 + 20.16,
			fieldy / 2 + 9.16,
			fieldy / 2 + 9.16
		)
	)
	list(
		annotate(
			"rect",
			xmin = 0,
			xmax = fieldx,
			ymin = 0,
			ymax = fieldy,
			fill = NA,
			color = "white"
		),
		annotate(
			"segment",
			x = fieldx / 2,
			xend = fieldx / 2,
			y = 0,
			yend = fieldy,
			color = "white"
		),
		geom_path(
			data = circle,
			aes(x, y),
			color = "white",
			inherit.aes = FALSE
		),
		geom_rect(
			data = boxes,
			aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
			fill = NA,
			color = "white",
			inherit.aes = FALSE
		)
	)
}

plotsnaps = function(results, name) {
	grid = expand.grid(
		x = seq(0, fieldx, by = 0.5),
		y = seq(0, fieldy, by = 0.5)
	)

	snaprows = sapply(snaptimes, function(t) which.min(abs(results$time - t)))
	snaps = results[snaprows, ]
	snaps$label = sprintf("t = %.2f s", snaps$time)

	heat = do.call(
		rbind,
		lapply(seq_len(nrow(snaps)), function(i) {
			d = dnorm(grid$x, snaps$predx[i], snaps$sdx[i]) *
				dnorm(grid$y, snaps$predy[i], snaps$sdy[i])
			data.frame(grid, density = d / max(d), label = snaps$label[i])
		})
	)

	sofar = do.call(
		rbind,
		lapply(seq_len(nrow(snaps)), function(i) {
			r = results[results$time <= snaps$time[i], c("truex", "truey")]
			data.frame(r, label = snaps$label[i])
		})
	)

	ggplot() +
		geom_raster(
			data = heat,
			aes(x, y, fill = density),
			interpolate = TRUE
		) +
		scale_fill_viridis_c(
			option = "inferno",
			name = "relative\nlikelihood"
		) +
		pitchlines() +
		geom_path(
			data = sofar,
			aes(truex, truey),
			color = "cyan",
			linewidth = 0.8
		) +
		geom_point(
			data = snaps,
			aes(truex, truey, shape = "true position"),
			color = "cyan",
			size = 2.5
		) +
		geom_point(
			data = snaps,
			aes(predx, predy, shape = "GP mean"),
			color = "white",
			size = 2.5
		) +
		geom_point(
			data = snaps,
			aes(ballx, bally, shape = "ball"),
			color = "white",
			fill = "grey60",
			size = 2.5
		) +
		scale_shape_manual(
			values = c("GP mean" = 4, ball = 21, "true position" = 16),
			breaks = c("GP mean", "ball", "true position"),
			guide = guide_legend(
				override.aes = list(
					color = c("white", "white", "cyan"),
					fill = c(NA, "grey60", NA)
				)
			)
		) +
		facet_wrap(~label, ncol = 2) +
		labs(
			title = paste0(
				"Where the GP thinks ",
				target,
				" is while hidden (",
				name,
				")"
			),
			subtitle = paste0(
				"player hidden from ",
				ts,
				" to ",
				te,
				" s, cyan line = true path so far"
			),
			x = "x (m)",
			y = "y (m)",
			shape = NULL
		) +
		theme_minimal() +
		theme(legend.key = element_rect(fill = "black", color = NA)) +
		coord_fixed(xlim = c(0, fieldx), ylim = c(0, fieldy), expand = FALSE)
}

plottime = function(results, name) {
	long = rbind(
		data.frame(
			time = results$time,
			coord = "x",
			true = results$truex,
			pred = results$predx,
			se = results$sdx
		),
		data.frame(
			time = results$time,
			coord = "y",
			true = results$truey,
			pred = results$predy,
			se = results$sdy
		)
	)

	ggplot(long, aes(time)) +
		geom_ribbon(
			aes(ymin = pred - 2.498 * se, ymax = pred + 2.498 * se),
			fill = "red",
			alpha = 0.15
		) +
		geom_line(aes(y = true, color = "true")) +
		geom_line(aes(y = pred, color = "predicted"), linetype = "dashed") +
		facet_wrap(~coord, ncol = 1, scales = "free_y") +
		scale_color_manual(values = c(true = "blue", predicted = "red")) +
		labs(
			title = paste0("GP prediction with 95% interval (", name, ")"),
			x = "time (s)",
			y = "position (m)",
			color = NULL
		) +
		theme_minimal()
}

cat("\n=== run 1: no ball position ===\n")
raw = fitpredict(ball = FALSE)
rawheat = plotsnaps(raw, "no ball")
rawtime = plottime(raw, "no ball")

ggsave(
	"257_P2/figs/gp_heatmap_no_ball.png",
	rawheat,
	width = 11,
	height = 7.5,
	bg = "white"
)
ggsave(
	"257_P2/figs/gp_time_no_ball.png",
	rawtime,
	width = 8,
	height = 5.5,
	bg = "white"
)

write.csv(
	cbind(model = "raw", raw),
	"257_P2/data/gp_predictions_no_ball.csv",
	row.names = FALSE
)

cat("\n=== run 1: yes ball position ===\n")
ball = fitpredict(ball = TRUE)
ballheat = plotsnaps(ball, "with ball")
balltime = plottime(ball, "with ball")

ggsave(
	"257_P2/figs/gp_heatmap_ball.png",
	ballheat,
	width = 11,
	height = 7.5,
	bg = "white"
)
ggsave(
	"257_P2/figs/gp_time_ball.png",
	balltime,
	width = 8,
	height = 5.5,
	bg = "white"
)

write.csv(
	cbind(model = "ball", ball),
	"257_P2/data/gp_predictions_ball.csv",
	row.names = FALSE
)


print(rawheat)
print(ballheat)


print(rawtime)
print(balltime)

print(summarize(raw, target))
print(summarize(ball, target))
