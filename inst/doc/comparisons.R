## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 4)
has_forecast <- requireNamespace("forecast", quietly = TRUE)

## -----------------------------------------------------------------------------
library(tsorder)

simulate_ar <- function(n, phi, seed) {
  set.seed(seed)
  as.numeric(arima.sim(list(ar = phi), n))
}

# One replication: the selected AR order for each method.
select_all <- function(x) {
  c(
    tsorder_pacf  = order_select(x, "pacf")$order,
    tsorder_jirak = order_select(x, "jirak_refit")$order,
    tsorder_bic   = ic_order(x, "bic")$order,
    stats_ar      = stats::ar(x, method = "yule-walker")$order
  )
}

## -----------------------------------------------------------------------------
x <- simulate_ar(500, c(1.2, -0.6), seed = 1)
select_all(x)

## -----------------------------------------------------------------------------
reps <- 20
hits <- sapply(1:reps, function(r) {
  x <- simulate_ar(300, c(0.5, 0, 0, 0.3), seed = 100 + r)
  select_all(x) == 4L
})
rowMeans(hits)

## ----eval = has_forecast------------------------------------------------------
set.seed(7)
y <- as.numeric(arima.sim(list(ar = 0.7, ma = 0.4), 400))

fit_ts <- fit_arima(y, method = "hr")
fit_aa <- forecast::auto.arima(y, seasonal = FALSE)

rbind(
  tsorder    = fit_ts$arma[c(1, 6, 2)],
  auto.arima = fit_aa$arma[c(1, 6, 2)]
)

## ----eval = has_forecast------------------------------------------------------
# Both are plain stats::arima fits, so forecast() applies to either.
h <- 12
f_ts <- forecast::forecast(fit_ts, h = h)
f_aa <- forecast::forecast(fit_aa, h = h)
round(cbind(tsorder = f_ts$mean, auto.arima = f_aa$mean)[1:6, ], 3)

## -----------------------------------------------------------------------------
sessionInfo()

