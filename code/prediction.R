library(GauPro)
library(ggplot2)

set.seed(67)

home = read.csv("257_P2/data/home.csv")
away = read.csv("257_P2/data/away.csv")

target = "Player1"
t0 = 0
tn = 500
ts = 30
te = 60
stride = 25
smoothsec = .16
snaptimes = seq(from = ts, to = te, length.out = 4)

fieldx = 105
fieldy = 68
fps = 25

getpositions = function(data, player, t0, tn, ball = FALSE) {
	keep = data$player == player | (ball & data$player == "Ball")
	rows = data[
		data$time >= t0 - 0.0001 & data$time < tn + 0.0001 & keep,
	]
	return(rows)
}

widen = function(rows, player) {
	p = rows[rows$player == player, c("frame", "time", "x", "y")]
	b = rows[rows$player == "Ball", c("frame", "x", "y")]
	names(b) = c("frame", "ballx", "bally")
	out = merge(p, b, by = "frame")
	out$x = out$x * fieldx
	out$y = out$y * fieldy
	out$ballx = out$ballx * fieldx
	out$bally = out$bally * fieldy
	out = out[order(out$frame), ]
	return(out)
}

trailmean = function(v, k) {
	as.numeric(stats::filter(v, rep(1 / k, k), sides = 1))
}

rows = getpositions(home, target, t0 - smoothsec, tn, ball = TRUE)
rows = rows[rows$period == 1, ]
truth = widen(rows, target)

k = smoothsec * fps
truth$smoothx = trailmean(truth$ballx, k)
truth$smoothy = trailmean(truth$bally, k)
truth = truth[truth$time >= t0 - 0.0001, ]
hidden = truth$time >= ts & truth$time <= te
trainall = truth[!hidden, ]
testall = truth[hidden, ]
lastseen = trainall[trainall$time < ts & !is.na(trainall$x), ]
lastseen = lastseen[nrow(lastseen), ]

fitpredict = function(cols, ball = TRUE) {
	train = trainall[complete.cases(trainall[, c("x", "y", cols)]), ]
	train = train[seq(1, nrow(train), by = stride), ]
	test = testall[complete.cases(testall[, cols]), ]

	Xtrain = as.matrix(train[, cols])
	Xtest = as.matrix(test[, cols])

	if (ball == FALSE) {
		Xtrain = subset(Xtrain, select = -c(ballx, bally))
		Xtest = subset(Xtest, select = -c(ballx, bally))
	}

	gpx = gpkm(Xtrain, train$x, kernel = "matern52")
	gpy = gpkm(Xtrain, train$y, kernel = "matern52")

	predx = gpx$pred(Xtest, se.fit = TRUE)
	predy = gpy$pred(Xtest, se.fit = TRUE)

	results = data.frame(
		time = test$time,
		ballx = test[[cols[1]]],
		bally = test[[cols[2]]],
		truex = test$x,
		truey = test$y,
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
	baseline = sqrt(
		(lastseen$x - results$truex)^2 + (lastseen$y - results$truey)^2
	)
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
							1.96 * results$sdx &
							abs(results$predy - results$truey) <=
								1.96 * results$sdy
					)
			),
			"%"
		),
		baseline = round(mean(baseline), 2)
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
			aes(ymin = pred - 1.96 * se, ymax = pred + 1.96 * se),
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

summary(raw$err)

cat("\n=== run 1: raw ball position ===\n")
raw = fitpredict(c("ballx", "bally", "time"), ball = FALSE)
rawheat = plotsnaps(raw, "raw ball")
rawtime = plottime(raw, "raw ball")
print(rawheat)
print(rawtime)
ggsave(
	"257_P2/gp_heatmap_raw.png",
	rawheat,
	width = 11,
	height = 7.5,
	bg = "white"
)
ggsave("257_P2/gp_time_raw.png", rawtime, width = 8, height = 5.5, bg = "white")

cat("\n=== run 2: ball smoothed over", smoothsec, "s ===\n")
smoothed = fitpredict(c("smoothx", "smoothy", "time"), ball = FALSE)
smoothname = paste0("ball smoothed over ", smoothsec, " s")
smoothheat = plotsnaps(smoothed, smoothname)
smoothtime = plottime(smoothed, smoothname)
print(smoothheat)
print(smoothtime)
ggsave(
	"257_P2/gp_heatmap_smoothed.png",
	smoothheat,
	width = 11,
	height = 7.5,
	bg = "white"
)
ggsave(
	"257_P2/gp_time_smoothed.png",
	smoothtime,
	width = 8,
	height = 5.5,
	bg = "white"
)

comparison = rbind(summarize(raw, "raw ball"), summarize(smoothed, smoothname))
cat("\n=== comparison (baseline = stand still at last-seen spot) ===\n")
print(comparison, row.names = FALSE)

write.csv(
	cbind(model = "raw", raw),
	"257_P2/gp_predictions_raw.csv",
	row.names = FALSE
)
write.csv(
	cbind(model = "smoothed", smoothed),
	"257_P2/gp_predictions_smoothed.csv",
	row.names = FALSE
)
