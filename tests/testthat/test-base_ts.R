context('test base_ts')

test_that('ARIMA plots use the requested prediction interval coverage', {
  series <- datasets::Nile
  model <- stats::arima(series, order = c(1, 0, 0))
  prediction <- stats::predict(model, n.ahead = 4)
  predicted <- as.numeric(prediction$pred)
  se <- as.numeric(prediction$se)

  plot.prediction <- function(...) {
    autoplot(model, data = series, predict = prediction, is.date = FALSE, ...)
  }
  ribbon <- function(plot) {
    layers <- ggplot2::ggplot_build(plot)$data
    Filter(function(layer) all(c('ymin', 'ymax') %in% names(layer)), layers)
  }

  default <- ribbon(plot.prediction())[[1L]]
  wide <- ribbon(plot.prediction(conf.int.value = 0.99))[[1L]]
  multiplier <- stats::qnorm(0.995)
  expect_equal(tail(default$ymin, length(se)), predicted - se)
  expect_equal(tail(default$ymax, length(se)), predicted + se)
  expect_equal(tail(wide$ymin, length(se)), predicted - multiplier * se)
  expect_equal(tail(wide$ymax, length(se)), predicted + multiplier * se)
  expect_equal(as.numeric(prediction$se), se)
  expect_length(ribbon(plot.prediction(conf.int = FALSE, conf.int.value = 0.99)), 0L)
  expect_error(plot.prediction(conf.int.value = 1), 'strictly between 0 and 1')
})

test_that('fortify.ts works for timeserieses', {
  skip_on_cran()
  skip_on_travis()
  skip_if_not_installed("zoo")
  skip_if_not_installed("vars")
  data(Canada, package = 'vars')
  library(zoo)

  p <- autoplot(Canada, columns = 'e', is.date = TRUE)
  expect_true(is(p, 'ggplot'))

  p <- autoplot(UKgas)
  expect_true(is(p, 'ggplot'))
})

test_that('dlmFiltered methods preserve the observation index and filtered level', {
  observations <- stats::ts(c(4, 6, 5), start = c(2020, 1), frequency = 12)
  states <- stats::ts(cbind(level = c(0, 3, 5, 5), trend = c(0, 1, 1, 0)),
                      start = c(2019, 12), frequency = 12)
  filtered <- structure(list(y = observations, m = states), class = 'dlmFiltered')

  fortified <- ggplot2::fortify(filtered, is.date = FALSE)
  expect_named(fortified, c('Index', 'Data', 'Fitted', 'Residuals'))
  expect_equal(fortified$Index, as.numeric(stats::time(observations)))
  expect_equal(fortified$Data, c(4, 6, 5))
  expect_equal(fortified$Fitted, c(3, 5, 5))
  expect_equal(fortified$Residuals, c(1, 1, 0))

  plot <- ggplot2::autoplot(filtered, is.date = FALSE)
  expect_equal(ggplot2::layer_data(plot, 1)$y, fortified$Data)
  expect_equal(ggplot2::layer_data(plot, 2)$y, fortified$Fitted)
})

test_that('dlmFiltered methods accept observations without a time-series index', {
  filtered <- structure(list(y = c(4, 6, 5), m = c(0, 3, 5, 5)), class = 'dlmFiltered')

  fortified <- ggplot2::fortify(filtered)
  expect_equal(fortified$Index, 1:3)
  expect_equal(fortified$Fitted, c(3, 5, 5))
  expect_equal(fortified$Residuals, c(1, 1, 0))
})
