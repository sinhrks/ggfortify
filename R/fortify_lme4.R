#' Convert a fitted mixed-effects model to a data frame
#'
#' @param model A fitted \pkg{lme4} model, such as one returned by
#'   \code{\link[lme4]{lmer}()} or \code{\link[lme4]{glmer}()}.
#' @param data Optional original data frame. Its row names must identify all
#'   observations used to fit the model. Defaults to the fitted model frame.
#' @param ... Additional arguments are unused.
#' @return A data frame with one row per observation used to fit the model,
#'   conditional fitted values in \code{.fitted}, and Pearson residuals in
#'   \code{.resid}.
#' @examples
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   model <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
#'   head(fortify(model))
#' }
#' @export
fortify.merMod <- function(model, data = NULL, ...) {
  frame <- stats::model.frame(model)
  rows <- rownames(frame)
  if (is.null(data)) {
    data <- frame
  } else {
    indices <- match(rows, rownames(data))
    if (!is.data.frame(data) || anyNA(indices)) {
      stop("'data' must contain the rows used to fit the model", call. = FALSE)
    }
    data <- data[indices, , drop = FALSE]
  }

  # na.exclude restores omitted observations in fitted values and residuals.
  data$.fitted <- unname(stats::fitted(model)[rows])
  data$.resid <- unname(stats::residuals(model, type = 'pearson')[rows])
  post_fortify(data)
}

#' Plot diagnostics for a fitted mixed-effects model
#'
#' @param object A fitted \pkg{lme4} model, such as one returned by
#'   \code{\link[lme4]{lmer}()} or \code{\link[lme4]{glmer}()}.
#' @inheritParams fortify.merMod
#' @param colour Point colour or the name of a column to map to colour.
#' @param size Point size.
#' @return A ggplot of Pearson residuals versus conditional fitted values.
#' @examples
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   model <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
#'   autoplot(model)
#' }
#' @export
autoplot.merMod <- function(object, data = NULL, colour = NULL, size = NULL, ...) {
  plot.data <- ggplot2::fortify(object, data = data)
  mapping <- ggplot2::aes(x = .data[['.fitted']], y = .data[['.resid']])
  ggplot2::ggplot(data = plot.data, mapping = mapping) +
    ggplot2::geom_hline(yintercept = 0, linetype = 'dashed', colour = '#888888') +
    geom_factory(ggplot2::geom_point, plot.data, colour = colour, size = size) +
    ggplot2::labs(x = 'Fitted values', y = 'Pearson residuals')
}

#' @rdname autoplot.merMod
#' @export
autoplot.lmerMod <- autoplot.merMod

#' @rdname autoplot.merMod
#' @export
autoplot.glmerMod <- autoplot.merMod
