test_that('mixed model plots show fitted values and Pearson residuals', {
  skip_if_not_installed('lme4')
  models <- list(
    lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy),
    lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd),
                data = lme4::cbpp, family = stats::binomial())
  )
  for (model in models) {
    fortified <- ggplot2::fortify(model)
    frame <- stats::model.frame(model)
    expect_equal(rownames(fortified), rownames(frame))
    expect_equal(fortified[names(frame)], frame[names(frame)])
    expect_equal(fortified$.fitted, unname(stats::fitted(model)))
    expect_equal(fortified$.resid,
                 unname(stats::residuals(model, type = 'pearson')))

    plot <- ggplot2::autoplot(model)
    expect_s3_class(plot, 'ggplot')
    points <- ggplot2::layer_data(plot, 2)
    expect_equal(points$x, fortified$.fitted)
    expect_equal(points$y, fortified$.resid)
  }

  plots <- ggplot2::autoplot(models)
  expect_s4_class(plots, 'ggmultiplot')
  expect_length(plots@plots, 2)
})

test_that('mixed model diagnostics align with the rows used in the fit', {
  skip_if_not_installed('lme4')
  data <- lme4::sleepstudy
  data$block <- rep(c('a', 'b'), length.out = nrow(data))
  rownames(data) <- paste0('row', seq_len(nrow(data)))
  data$Reaction[c(2, 4)] <- NA_real_
  for (action in c(stats::na.omit, stats::na.exclude)) {
    model <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = data,
                        subset = Days > 0, na.action = action)
    rows <- rownames(stats::model.frame(model))
    fortified <- ggplot2::fortify(model, data = data[nrow(data):1, ])
    expect_equal(rownames(fortified), rows)
    expect_equal(fortified$block, data[rows, 'block'])
    expect_equal(fortified$.fitted, unname(stats::fitted(model)[rows]))
    expect_equal(fortified$.resid,
                 unname(stats::residuals(model, type = 'pearson')[rows]))

    plot <- ggplot2::autoplot(model, data = data, colour = 'block')
    expect_equal(length(unique(ggplot2::layer_data(plot, 2)$colour)), 2)
    expect_error(ggplot2::fortify(model, data = data[-match(rows[1], rownames(data)), ]),
                 'must contain the rows')
  }
})
