# ---------------------------------------------------------------
# Kernel comparison add-on
# Run AFTER your main script (it reuses wide, predictors, responses,
# hidden, stride, target, ts, te, snaptimes, summarize, plotsnaps).
# Everything here is computed from the real data; no random draws.
# ---------------------------------------------------------------
library(GauPro)
library(ggplot2)

dir.create("257_P2/figs", showWarnings = FALSE)

kernels = c("matern52", "matern32", "exponential")
use_ball = TRUE # flip to FALSE to compare kernels without the ball

# ---- 1. fit the model with each kernel --------------------------
fitpredict_k = function(kernel, ball = TRUE) {
	cols = predictors
	if (ball) cols = c(cols, "ballx", "bally")

	train = wide[!hidden & complete.cases(wide[, c(cols, responses)]), ]
	train = train[seq(1, nrow(train), by = stride), ]
	test = wide[hidden & complete.cases(wide[, cols]), ]

	Xtrain = scale(as.matrix(train[, cols, drop = FALSE]))
	ctr = attr(Xtrain, "scaled:center")
	scl = attr(Xtrain, "scaled:scale")
	Xtest = scale(as.matrix(test[, cols, drop = FALSE]), center = ctr, scale = scl)

	secs = system.time({
		gpx = gpkm(Xtrain, train[[responses[1]]], kernel = kernel)
		gpy = gpkm(Xtrain, train[[responses[2]]], kernel = kernel)
	})[["elapsed"]]

	px = gpx$pred(Xtest, se.fit = TRUE)
	py = gpy$pred(Xtest, se.fit = TRUE)

	res = data.frame(
		time = test$time,
		ballx = test$ballx,
		bally = test$bally,
		truex = test[[responses[1]]],
		truey = test[[responses[2]]],
		predx = px$mean,
		predy = py$mean,
		sdx = px$se,
		sdy = py$se
	)
	res$err = sqrt((res$predx - res$truex)^2 + (res$predy - res$truey)^2)
	attr(res, "ntrain") = nrow(train)
	attr(res, "secs") = secs
	attr(res, "loglik") = c(x = gpx$loglikelihood(), y = gpy$loglikelihood())
	# keep what we need to evaluate the fitted kernel on the data later
	attr(res, "gpx") = gpx
	attr(res, "cols") = cols
	attr(res, "center") = ctr
	attr(res, "scale") = scl
	res
}

fits = list()
for (k in kernels) {
	cat("fitting", k, "...\n")
	fits[[k]] = tryCatch(
		fitpredict_k(k, ball = use_ball),
		error = function(e) {
			message("  ", k, " failed: ", conditionMessage(e))
			NULL
		}
	)
}
fits = Filter(Negate(is.null), fits)

# ---- 2. fitted kernels on the data ------------------------------
# For each snapshot time in the hidden window, compute the fitted
# kernel's correlation between that frame's covariates (everyone
# else's positions [+ ball]) and every other frame in the match.
# High correlation = "the GP borrows from this frame to guess where
# the target is". This is what the kernel actually does with the data.
kernel_on_data = function(res, kname) {
	gp = attr(res, "gpx")
	cols = attr(res, "cols")
	ok = complete.cases(wide[, cols])
	Xall = scale(
		as.matrix(wide[ok, cols, drop = FALSE]),
		center = attr(res, "center"),
		scale = attr(res, "scale")
	)
	tall = wide$time[ok]

	do.call(rbind, lapply(snaptimes, function(t0) {
		i0 = which.min(abs(tall - t0))
		x0 = Xall[i0, , drop = FALSE]
		kv = as.vector(gp$kernel$k(Xall, x0))
		k00 = as.vector(gp$kernel$k(x0, x0))
		data.frame(
			kernel = kname,
			ref = sprintf("ref t = %.1f s", tall[i0]),
			time = tall,
			corr = kv / k00
		)
	}))
}

kd = do.call(rbind, lapply(names(fits), function(k) kernel_on_data(fits[[k]], k)))

p_kdata = ggplot(kd, aes(time, corr, color = ref)) +
	annotate("rect", xmin = ts, xmax = te, ymin = -Inf, ymax = Inf,
		fill = "grey80", alpha = 0.5) +
	geom_line(linewidth = 0.5) +
	facet_wrap(~kernel, ncol = 1) +
	labs(
		title = "Fitted kernels evaluated on the match",
		subtitle = paste0(
			"correlation between a hidden-window frame and every other frame ",
			"(grey = ", target, " hidden)"
		),
		x = "time (s)",
		y = "kernel correlation",
		color = NULL
	) +
	theme_minimal() +
	theme(legend.position = "bottom")

print(p_kdata)
ggsave("257_P2/figs/gp_kernels_on_data.png", p_kdata, width = 10, height = 10, bg = "white")

# ---- 3. summary table -------------------------------------------
# NLPD = mean negative log predictive density (lower is better).
nlpd = function(res) {
	mean(
		-dnorm(res$truex, res$predx, res$sdx, log = TRUE) -
			dnorm(res$truey, res$predy, res$sdy, log = TRUE)
	)
}

comp = do.call(rbind, lapply(names(fits), function(k) {
	res = fits[[k]]
	s = summarize(res, k)
	s$meansd = round(mean(sqrt(res$sdx^2 + res$sdy^2)), 2)
	s$nlpd = round(nlpd(res), 2)
	s$trainloglik = round(sum(attr(res, "loglik")), 1)
	s$fitsecs = round(attr(res, "secs"), 1)
	s
}))
comp = comp[order(comp$nlpd), ]
print(comp, row.names = FALSE)
write.csv(comp, "257_P2/data/gp_kernel_comparison.csv", row.names = FALSE)

# ---- 4. prediction comparison plots -----------------------------
allres = do.call(rbind, lapply(names(fits), function(k) {
	r = fits[[k]]
	data.frame(kernel = k, r[, c("time", "truex", "truey", "predx", "predy",
		"sdx", "sdy", "err")])
}))

long = rbind(
	data.frame(allres[, c("kernel", "time")], coord = "x",
		true = allres$truex, pred = allres$predx, se = allres$sdx),
	data.frame(allres[, c("kernel", "time")], coord = "y",
		true = allres$truey, pred = allres$predy, se = allres$sdy)
)
truthline = unique(long[, c("time", "coord", "true")])

p_time = ggplot(long, aes(time)) +
	geom_ribbon(aes(ymin = pred - 1.96 * se, ymax = pred + 1.96 * se, fill = kernel),
		alpha = 0.12) +
	geom_line(aes(y = pred, color = kernel), linewidth = 0.7) +
	geom_line(data = truthline, aes(time, true), color = "black", linewidth = 0.9) +
	facet_grid(coord ~ kernel, scales = "free_y") +
	labs(
		title = paste0(target, " while hidden: prediction by kernel"),
		subtitle = "black = truth, colored = GP mean +/- 1.96 se",
		x = "time (s)",
		y = "position (m)"
	) +
	theme_minimal() +
	theme(legend.position = "none")

p_err = ggplot(allres, aes(time, err, color = kernel)) +
	geom_line(linewidth = 0.7) +
	labs(title = "Euclidean error over the hidden window",
		x = "time (s)", y = "error (m)") +
	theme_minimal()

p_calib = ggplot(allres, aes(sqrt(sdx^2 + sdy^2), err, color = kernel)) +
	geom_point(alpha = 0.4, size = 1) +
	geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
	labs(
		title = "Is the uncertainty honest?",
		subtitle = "above the dashed line = error larger than the GP claimed",
		x = "predicted sd (m)",
		y = "actual error (m)"
	) +
	theme_minimal()

print(p_time)
print(p_err)
print(p_calib)
ggsave("257_P2/figs/gp_kernels_time.png", p_time, width = 13, height = 5.5, bg = "white")
ggsave("257_P2/figs/gp_kernels_error.png", p_err, width = 8, height = 4.5, bg = "white")
ggsave("257_P2/figs/gp_kernels_calibration.png", p_calib, width = 7, height = 5, bg = "white")

# your existing heatmap works per kernel too, e.g.:
# print(plotsnaps(fits[["exponential"]], "exponential kernel"))
