#' Convert fitted PLS or PCR scores to a data frame
#'
#' @param model A fitted `mvr` object, such as one returned by
#'   `pls::plsr()` or `pls::pcr()`.
#' @param data Optional data frame with one row per fitted observation, in
#'   the same order as the scores. Score columns take precedence over
#'   metadata columns with the same name.
#' @param ... Other arguments passed to methods.
#' @return A data frame containing the component scores and optional metadata.
#' @md
#' @export
fortify.mvr <- function(model, data = NULL, ...) {
  if (is.null(model$scores)) {
    stop('The mvr model does not contain fitted scores.', call. = FALSE)
  }
  scores <- as.data.frame(unclass(model$scores))
  if (!is.null(data)) {
    data <- ggplot2::fortify(data)
    if (nrow(data) != nrow(scores)) {
      stop('Supply one data row per fitted score.', call. = FALSE)
    }
  }
  post_fortify(cbind_wraps(scores, data))
}

#' Plot fitted PLS or PCR component scores
#'
#' @param object A fitted `mvr` object with at least two components.
#' @inheritParams fortify.mvr
#' @param x,y Component numbers for the horizontal and vertical axes.
#' @param variance_percentage Include the percentage of predictor variance
#'   explained by each component in its default axis label, when available.
#' @param xlab,ylab Optional axis labels.
#' @param ... Other arguments passed to [ggbiplot()], such as
#'   `loadings = TRUE` to draw the predictor loadings.
#' @return A ggplot.
#' @md
#' @export
autoplot.mvr <- function(object, data = NULL, x = 1, y = 2,
                         variance_percentage = TRUE,
                         xlab = NULL, ylab = NULL, ...) {
  scores <- ggplot2::fortify(object, data = data)
  components <- c(x, y)
  if (length(x) != 1L || length(y) != 1L || !is.numeric(components) ||
      !all(components %in% seq_len(ncol(object$scores))) || x == y) {
    stop('Select two distinct fitted components for x and y.', call. = FALSE)
  }

  columns <- colnames(object$scores)[components]
  scores <- scores[, c(columns, setdiff(names(scores), columns)), drop = FALSE]
  scores$rownames <- rownames(scores)
  loadings <- NULL
  if (!is.null(object$loadings)) {
    loadings <- as.data.frame(unclass(object$loadings))[, columns, drop = FALSE]
    loadings$rownames <- rownames(loadings)
  }

  labels <- columns
  if (variance_percentage && isTRUE(object$Xtotvar > 0) &&
      length(object$Xvar) >= max(components)) {
    percentage <- round(100 * object$Xvar[components] / object$Xtotvar, 2)
    labels <- paste0(columns, ' (', percentage, '%)')
  }
  if (is.null(xlab)) {
    xlab <- labels[1L]
  }
  if (is.null(ylab)) {
    ylab <- labels[2L]
  }
  ggbiplot(scores, loadings, xlab = xlab, ylab = ylab, ...)
}
