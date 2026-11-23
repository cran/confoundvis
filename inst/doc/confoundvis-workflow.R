## ----setup, include = FALSE---------------------------------------------------
has_sm <- requireNamespace("sensemakr", quietly = TRUE)
has_kf <- requireNamespace("konfound", quietly = TRUE)
has_ev <- requireNamespace("EValue", quietly = TRUE)
has_dos2 <- requireNamespace("DOS2", quietly = TRUE)
has_iv <- requireNamespace("iv.sensemakr", quietly = TRUE)
has_dml <- requireNamespace("DoubleML", quietly = TRUE) &&
  requireNamespace("mlr3learners", quietly = TRUE)
knitr::opts_chunk$set(collapse = TRUE, comment = "#>",
                      fig.width = 6.5, fig.height = 4, eval = has_sm)

## ----eval = !has_sm, echo = FALSE, results = "asis"---------------------------
# cat("*This vignette needs the 'sensemakr' package for the example data;",
#     "install it to see the output.*")

## ----model--------------------------------------------------------------------
library(confoundvis)
data("darfur", package = "sensemakr")

fit <- lm(peacefactor ~ directlyharmed + age + farmer_dar + herder_dar +
            pastvoted + hhsize_darfur + female + village, data = darfur)
coef(summary(fit))["directlyharmed", ]

## ----path-r2------------------------------------------------------------------
p_r2 <- sens_path_lm(fit, treatment = "directlyharmed",
                     lambda = seq(0, 0.3, by = 0.001))
p_r2

## ----path-itcv----------------------------------------------------------------
it <- itcv_lm(fit, treatment = "directlyharmed",
              lambda = seq(0, 0.3, by = 0.001))
c(r = it$r, r_crit = it$r_crit, ITCV = it$itcv,
  ITCV_unconditional = it$itcv_unconditional)

## ----curve-r2-----------------------------------------------------------------
plot_robustness_curve(p_r2, points = FALSE)

## ----curve-itcv---------------------------------------------------------------
plot_robustness_curve(it$path, points = FALSE)

## ----impacts------------------------------------------------------------------
imp <- covariate_impacts(fit, "directlyharmed", metric = "partial_r2")
imp[order(-imp$impact), c("covariate", "term_df", "r2dz.x", "r2yz.dx",
                          "bias_index")]

## ----love---------------------------------------------------------------------
plot_sensitivity_love(imp)

## ----love-itcv----------------------------------------------------------------
imp_it <- covariate_impacts(fit, "directlyharmed", metric = "itcv")
plot_sensitivity_love(imp_it)

## ----contour, fig.width = 6, fig.height = 6.3---------------------------------
plot_sensitivity_contour(itcv = it,
                         benchmarks = imp_it[!is.na(imp_it$r_yu), ],
                         limits = c(-0.5, 0.5))

## ----report-------------------------------------------------------------------
sens_report(p_r2)
sens_report(it$path)

## ----sensemakr----------------------------------------------------------------
s <- sensemakr::sensemakr(fit, treatment = "directlyharmed",
                          benchmark_covariates = "female", kd = 1:3)
p_sm <- from_sensemakr(s, lambda = seq(0, 0.3, by = 0.001))
robustness_points(p_sm)
unlist(s$sensitivity_stats[c("rv_q", "rv_qa")])

## ----konfound, eval = has_sm && has_kf----------------------------------------
k <- suppressWarnings(suppressMessages(
  konfound::konfound(fit, directlyharmed, to_return = "raw_output")))
p_kf <- from_konfound(k, lambda = seq(0, 0.3, by = 0.001))
c(confoundvis = it$itcv, konfound_itcvGz = k$itcvGz)

## ----evalue, eval = has_ev----------------------------------------------------
e <- EValue::evalues.RR(est = 1.8, lo = 1.3, hi = 2.5)
p_ev <- from_evalue(e, lambda = seq(1, 4, by = 0.01))
plot_robustness_curve(p_ev, points = FALSE)

## ----pairs, eval = has_dos2---------------------------------------------------
data("werfel", package = "DOS2")
d <- werfel$serpc_p - werfel$cerpc_p
p_gam <- sens_path_pairs(d, gamma = seq(1, 6, by = 0.01))
robustness_points(p_gam)
sens_report(p_gam)
plot_robustness_curve(p_gam, points = FALSE)

## ----rd, eval = TRUE----------------------------------------------------------
library(confoundvis)
set.seed(104)
n <- 2000
example_data <- data.frame(baseline = rnorm(n))
example_data$treated <- rbinom(n, 1, plogis(-0.2 + 0.5 * example_data$baseline))
example_data$event <- rbinom(
  n, 1, plogis(-1.5 + 0.45 * example_data$treated + 0.4 * example_data$baseline)
)

fit_b <- glm(event ~ treated + baseline, family = binomial(), data = example_data)
rd <- sens_risk_difference(fit_b, "treated", p1 = 0.4, p0 = 0.2, threshold = 0.02)
sens_report(rd)
plot_robustness_curve(rd, points = FALSE)

## ----iv, eval = has_iv--------------------------------------------------------
data("card", package = "iv.sensemakr")
xm <- model.matrix(~ exper + expersq + black + south + smsa + reg661 + reg662 +
                     reg663 + reg664 + reg665 + reg666 + reg667 + reg668 + smsa66,
                   data = card)
iv <- iv.sensemakr::iv_fit(card$lwage, card$educ, card$nearc4, xm)
p_iv <- from_iv_sensemakr(iv.sensemakr::sensemakr(iv, benchmark_covariates = c("black", "smsa")))
robustness_points(p_iv)

## ----dml, eval = has_dml------------------------------------------------------
library(DoubleML)
set.seed(1)
dat <- make_plr_CCDDHNR2018(n_obs = 500, return_type = "data.table")
plr <- DoubleMLPLR$new(DoubleMLData$new(dat, y_col = "y", d_cols = "d"),
                       ml_l = mlr3::lrn("regr.lm"), ml_m = mlr3::lrn("regr.lm"))
plr$fit(store_predictions = TRUE)
p_dml <- sens_dml(plr)
robustness_points(p_dml)

## ----surface-r2, fig.width = 6.5, fig.height = 5------------------------------
s_r2 <- sens_surface(p_r2)
s_r2
plot_sensitivity_surface(s_r2, benchmarks = head(imp[order(-imp$impact), ], 4))

## ----surface-pairs, eval = has_dos2, fig.width = 6.5, fig.height = 5----------
plot_sensitivity_surface(sens_surface(p_gam))

## ----table--------------------------------------------------------------------
sens_table(partial_r2 = p_r2, itcv = it$path, sensemakr = p_sm)

