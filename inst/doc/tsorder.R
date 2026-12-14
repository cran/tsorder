## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 4)

## -----------------------------------------------------------------------------
library(tsorder)
set.seed(1)
x <- arima.sim(list(ar = c(1.2, -0.6)), 400)

fit <- order_select(x)   # PACF-clip with the benchmark-chosen defaults
fit

## -----------------------------------------------------------------------------
ggplot2::autoplot(fit)

## -----------------------------------------------------------------------------
order_select(x, method = "bic")$order
ic_order(x, criterion = "bic", method = "burg")$order

## -----------------------------------------------------------------------------
y <- arima.sim(list(ma = c(0.6, 0.3)), 2000)
fh_order(y, statistic = "acf_bartlett")$order   # MA order via Bartlett band
fh_order(y, statistic = "inverse_pacf")$order   # MA order via the inverse PACF

z <- arima.sim(list(ar = 0.5, ma = 0.5), 1000)
hannan_rissanen(z)[c("p", "q")]                 # ARMA (p, q)

## -----------------------------------------------------------------------------
noisy <- x + rnorm(length(x), sd = 1)
c(ar_order_bic = ic_order(noisy, "bic")$order,
  mcmillan = svc_order(noisy)$order)

## -----------------------------------------------------------------------------
fit <- fit_arima(x)           # ARIMA(2, 0, 0) here
fit
predict(fit, n.ahead = 4)$pred

## ----eval = requireNamespace("forecast", quietly = TRUE)----------------------
forecast::forecast(fit, h = 6)

## -----------------------------------------------------------------------------
f <- order_select(x)
generics::glance(f)
head(generics::tidy(f))

## -----------------------------------------------------------------------------
rw <- cumsum(as.numeric(x))
integration_order(rw)$d

