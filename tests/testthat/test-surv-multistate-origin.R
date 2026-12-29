test_that('connected multistate curves start at each stratum initial distribution', {
  skip_if_not_installed('survival')
  data <- data.frame(
    start = rep(10, 5),
    stop = 11:15,
    event = factor(c('B', 'censor', 'censor', 'B', 'censor'),
                   levels = c('censor', 'A', 'B')),
    initial = factor(c('A', 'A', 'B', 'A', 'B')),
    group = c('one', 'one', 'one', 'two', 'two'),
    id = 1:5
  )
  fit <- survival::survfit(survival::Surv(start, stop, event) ~ group,
                          data = data, id = id, istate = initial, start.time = 10)
  connected <- ggplot2::fortify(fit, surv.connect = TRUE)
  original <- ggplot2::fortify(fit)
  origin <- connected[connected$time == 10, ]

  expect_equal(nrow(origin), 4L)
  expect_equal(with(origin, tapply(pstate, list(strata, event), sum)),
               matrix(c(2/3, 1/2, 1/3, 1/2), nrow = 2,
                      dimnames = list(c('one', 'two'), c('A', 'B'))))
  expect_true(all(is.na(origin$lower) & is.na(origin$upper)))
  observed <- connected[connected$time > 10, ]
  rownames(observed) <- NULL
  expect_equal(observed, original)

  with_origin <- survival::survfit0(fit)
  expect_equal(ggplot2::fortify(with_origin, surv.connect = TRUE),
               ggplot2::fortify(with_origin))
})
