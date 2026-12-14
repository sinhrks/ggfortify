make_mvr_fixture <- function() {
  scores <- matrix(seq_len(9), nrow = 3,
                   dimnames = list(letters[1:3], paste('Comp', 1:3)))
  loadings <- matrix(c(0.2, 0.5, 0.4, 0.7, 0.3, 0.8), nrow = 2,
                     dimnames = list(c('a', 'b'), colnames(scores)))
  structure(list(scores = structure(scores, class = 'scores'),
                 loadings = structure(loadings, class = 'loadings'),
                 Xvar = c(5, 3, 1), Xtotvar = 10), class = 'mvr')
}

test_that('fortify.mvr keeps scores and aligns row metadata', {
  fit <- make_mvr_fixture()
  metadata <- data.frame(group = letters[1:3])
  metadata[['Comp 1']] <- -1
  d <- ggplot2::fortify(fit, data = metadata)
  expect_equal(d[, 1:3], as.data.frame(unclass(fit$scores)))
  expect_identical(d$group, metadata$group)
  expect_error(ggplot2::fortify(fit, data = metadata[-1, ]),
               'one data row per fitted score')
})

test_that('autoplot.mvr draws the selected components and loadings', {
  fit <- make_mvr_fixture()
  p <- ggplot2::autoplot(fit, x = 3, y = 1, loadings = TRUE)
  expect_equal(names(p$data)[1:2], c('Comp 3', 'Comp 1'))
  expect_equal(p$labels$x, 'Comp 3 (10%)')
  expect_equal(p$labels$y, 'Comp 1 (50%)')
  layers <- ggplot2::ggplot_build(p)$data
  expect_equal(layers[[1L]]$x, unname(fit$scores[, 3]))
  expect_equal(layers[[1L]]$y, unname(fit$scores[, 1]))
  expect_equal(nrow(layers[[2L]]), nrow(fit$loadings))

  p <- ggplot2::autoplot(fit, variance_percentage = FALSE, xlab = 'Score A')
  expect_equal(p$labels$x, 'Score A')
  expect_equal(p$labels$y, 'Comp 2')
  expect_error(ggplot2::autoplot(fit, x = 4), 'two distinct fitted components')
  expect_error(ggplot2::autoplot(fit, x = '1'), 'two distinct fitted components')
})
