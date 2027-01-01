#' Build a points-based scorecard
#'
#' Groups each feature, measures how risky each group is, and turns the result
#' into whole-number points. **More points always means less risk of the event.**
#'
#' @details
#' Each feature goes through the same steps:
#'
#' 1. Values are grouped. Numbers are cut into ranges, text values with few rows
#'    are combined, and missing values get a group of their own.
#' 2. Each group gets a weight of evidence: the log of its share of non-events
#'    over its share of events.
#' 3. Features that separate the outcomes too weakly are dropped.
#' 4. Logistic regression finds how much each feature should count. A feature
#'    that would award points backwards next to the others is dropped.
#' 5. The results are scaled to points and rounded.
#'
#' Probabilities are calculated from the rounded points, so a score worked out
#' by hand from the printed scorecard matches [predict()][predict.pointcard]
#' exactly.
#'
#' @param data A data frame.
#' @param outcome Name of the outcome column. It must hold 0 and 1, or `FALSE`
#'   and `TRUE`, where 1 or `TRUE` is the event to predict. Missing values are
#'   not allowed.
#' @param features Names of the columns to use. All other columns by default.
#' @param max_bins Largest number of groups per feature, not counting the group
#'   for missing values.
#' @param min_share Smallest share of rows a group may hold, between 0 and 0.5.
#'   Does not apply to missing values, or to rare text values once combined.
#' @param min_iv Features with a lower information value are dropped.
#' @param monotonic Should risk only rise, or only fall, as a number grows?
#' @param base_score,base_odds `base_score` points means `base_odds` non-events
#'   for every event.
#' @param pdo Extra points that double those odds.
#'
#' @return An object of class `pointcard`. Use [bins()] to see the points,
#'   [predict()][predict.pointcard] to score new data and [reasons()] to explain
#'   scores.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", features = setdiff(names(accounts), c("default", "sex")))
#' card
#' head(predict(card, accounts))
pointcard <- function(data, outcome, features = NULL, max_bins = 8, min_share = 0.05, min_iv = 0.02,
                      monotonic = TRUE, base_score = 600, base_odds = 20, pdo = 40) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  data <- as.data.frame(data)
  check_number(max_bins, "max_bins", 2, Inf)
  check_number(min_share, "min_share", 0, 0.5)
  check_number(min_iv, "min_iv", 0, Inf)
  check_number(base_score, "base_score", -Inf, Inf)
  check_number(base_odds, "base_odds", 0, Inf, open = TRUE)
  check_number(pdo, "pdo", 0, Inf, open = TRUE)
  if (!is.character(outcome) || length(outcome) != 1 || !outcome %in% names(data)) {
    stop("`outcome` must be the name of one column in `data`.", call. = FALSE)
  }
  y <- check_outcome(data[[outcome]])
  if (is.null(features)) features <- setdiff(names(data), outcome)
  if (outcome %in% features) stop("`features` must not include the outcome.", call. = FALSE)
  check_columns(data, features)
  for (f in features) {
    x <- data[[f]]
    if (!(is.numeric(x) || is.character(x) || is.factor(x) || is.logical(x)) || is.matrix(x)) {
      stop("Feature `", f, "` must hold numbers, text, a factor or TRUE/FALSE.", call. = FALSE)
    }
  }

  dropped <- data.frame(feature = character(), reason = character())
  drop <- function(f, why) rbind(dropped, data.frame(feature = f, reason = why))
  tabs <- list()
  for (f in features) {
    x <- data[[f]]
    if (length(unique(x)) < 2 || all(is.na(x))) {
      dropped <- drop(f, "has only one value")
      next
    }
    t <- bin_feature(x, y, max_bins, min_share, monotonic)
    if (sum(t$iv) < min_iv) dropped <- drop(f, sprintf("information value %.3f is below %s", sum(t$iv), format(min_iv)))
    else tabs[[f]] <- t
  }
  repeat {
    if (!length(tabs)) stop("No feature separates the outcomes well enough. Try a lower `min_iv`.", call. = FALSE)
    W <- vapply(names(tabs), function(f) tabs[[f]]$woe[bin_id(data[[f]], tabs[[f]])], numeric(nrow(data)))
    fit <- stats::glm.fit(cbind(1, W), y, family = stats::binomial())
    b <- stats::setNames(fit$coefficients[-1], names(tabs))
    # A missing coefficient means an exact copy of another feature.
    bad <- if (anyNA(b)) which(is.na(b))[1] else if (any(b >= 0)) which.max(b) else break
    dropped <- drop(names(tabs)[bad], "adds nothing beyond the other features")
    tabs[[bad]] <- NULL
  }
  if (!fit$converged) warning("The regression did not converge. A feature may predict the outcome perfectly.", call. = FALSE)

  factor <- pdo / log(2)
  offset <- base_score - factor * log(base_odds)
  base <- (offset - fit$coefficients[[1]] * factor) / length(tabs)
  tabs <- Map(function(t, beta) {
    t$points <- as.integer(round(base - beta * t$woe * factor))
    t
  }, tabs, b)
  structure(list(tables = tabs, neutral = as.integer(round(base)), factor = factor, offset = offset, coefficients = b,
                 dropped = dropped, outcome = outcome, n = length(y), events = sum(y),
                 scale = c(base_score = base_score, base_odds = base_odds, pdo = pdo)), class = "pointcard")
}

#' Score new data
#'
#' @param object A scorecard from [pointcard()].
#' @param newdata A data frame with the same feature columns.
#' @param type `"prob"` for the probability of the event, `"score"` for total
#'   points, or `"points"` for a matrix with the points of each feature.
#' @param ... Not used.
#'
#' @details A value the scorecard has never seen, such as new text, or a missing
#'   value in a feature that had none, earns the points of an average-risk
#'   group, with a warning.
#'
#' @return A numeric vector, or a matrix for `type = "points"`.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", c("status", "avg_payment"))
#' new <- data.frame(status = c("on time", "2+ months late"), avg_payment = c(9000, NA))
#' predict(card, new)
#' predict(card, new, type = "points")
predict.pointcard <- function(object, newdata, type = c("prob", "score", "points"), ...) {
  type <- match.arg(type)
  if (!is.data.frame(newdata)) stop("`newdata` must be a data frame.", call. = FALSE)
  newdata <- as.data.frame(newdata)
  check_columns(newdata, names(object$tables))
  P <- matrix(0, nrow(newdata), length(object$tables), dimnames = list(NULL, names(object$tables)))
  for (f in names(object$tables)) {
    t <- object$tables[[f]]
    x <- newdata[[f]]
    wants_number <- any(!is.na(t$upper))
    if (wants_number && !is.numeric(x) && !all(is.na(x))) stop("Feature `", f, "` must hold numbers.", call. = FALSE)
    id <- bin_id(if (wants_number) as.numeric(x) else x, t)
    if (anyNA(id)) {
      warning(sum(is.na(id)), " value(s) of `", f, "` were not seen when fitting and get average points.", call. = FALSE)
    }
    p <- t$points[id]
    p[is.na(id)] <- object$neutral
    P[, f] <- p
  }
  if (type == "points") return(P)
  score <- rowSums(P)
  if (type == "score") score else to_probability(object, score)
}

to_probability <- function(card, score) stats::plogis((card$offset - score) / card$factor)

#' Look up the points
#'
#' @param card A scorecard from [pointcard()].
#' @param feature One feature name, or `NULL` for all.
#' @return A data frame with one row per group: its label, number of rows,
#'   event rate, weight of evidence, information value and points.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", c("status", "avg_payment"))
#' bins(card, "status")
bins <- function(card, feature = NULL) {
  check_card(card)
  if (is.null(feature)) feature <- names(card$tables)
  unknown <- setdiff(feature, names(card$tables))
  if (length(unknown)) stop("Not in the scorecard: ", paste(unknown, collapse = ", "), call. = FALSE)
  out <- do.call(rbind, lapply(feature, function(f) {
    cbind(feature = f, card$tables[[f]][c("label", "n", "event_rate", "woe", "iv", "points")])
  }))
  rownames(out) <- NULL
  out
}

#' Explain scores
#'
#' Lists the features that cost each row the most points, compared with the
#' best group of that feature.
#'
#' @param card A scorecard from [pointcard()].
#' @param newdata A data frame to explain.
#' @param n Largest number of reasons per row.
#' @return A data frame with one row per reason: the `row` of `newdata`, the
#'   `rank` of the reason, the `feature`, the `group` the value fell in and the
#'   `points_lost`. Rows that lost no points do not appear.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", c("status", "months_late", "avg_payment"))
#' reasons(card, accounts[1:2, ])
reasons <- function(card, newdata, n = 3) {
  check_card(card)
  check_number(n, "n", 1, Inf)
  P <- stats::predict(card, newdata, type = "points")
  best <- vapply(card$tables, function(t) max(t$points), numeric(1))
  lost <- matrix(best, nrow(P), ncol(P), byrow = TRUE) - P
  out <- lapply(seq_len(nrow(P)), function(i) {
    o <- order(-lost[i, ])
    o <- utils::head(o[lost[i, o] > 0], n)
    f <- colnames(P)[o]
    group <- vapply(f, function(k) {
      t <- card$tables[[k]]
      x <- newdata[[k]][i]
      id <- bin_id(if (any(!is.na(t$upper))) as.numeric(x) else x, t)
      if (is.na(id)) "not seen when fitting" else t$label[id]
    }, "")
    data.frame(row = rep(i, length(o)), rank = seq_along(o), feature = f, group = unname(group), points_lost = unname(lost[i, o]))
  })
  do.call(rbind, c(out, list(make.row.names = FALSE)))
}

#' @export
print.pointcard <- function(x, ...) {
  cat("Scorecard for `", x$outcome, "`: ", length(x$tables), " features, ", format(x$n, big.mark = ","), " rows, ",
      sprintf("%.1f%%", 100 * x$events / x$n), " events\n", sep = "")
  cat("More points means less risk. ", x$scale[["base_score"]], " points = ", x$scale[["base_odds"]], ":1 odds against the event, +",
      x$scale[["pdo"]], " doubles them.\n", sep = "")
  for (f in names(x$tables)) {
    t <- x$tables[[f]]
    cat("\n", f, "\n", sep = "")
    cat(paste0("  ", format(t$label), "  ", format(t$points, width = 5), "\n"), sep = "")
  }
  if (nrow(x$dropped)) {
    cat("\nDropped:\n")
    cat(paste0("  ", x$dropped$feature, ": ", x$dropped$reason, "\n"), sep = "")
  }
  invisible(x)
}

#' Plot the points of each feature
#'
#' @param x A scorecard from [pointcard()].
#' @param feature Feature names to plot, or `NULL` for all.
#' @param col Bar colour.
#' @param ... Not used.
#' @return `x`, invisibly.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", c("status", "avg_payment"))
#' plot(card)
plot.pointcard <- function(x, feature = NULL, col = "#08683f", ...) {
  b <- bins(x, feature)
  f <- unique(b$feature)
  k <- ceiling(sqrt(length(f)))
  old <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old))
  widest <- max(graphics::strwidth(b$label, units = "inches", cex = 0.85))
  graphics::par(mfrow = c(ceiling(length(f) / k), k), mai = c(0.55, widest + 0.25, 0.45, 0.35))
  for (i in f) {
    d <- b[b$feature == i, ]
    d <- d[rev(seq_len(nrow(d))), ]
    at <- graphics::barplot(d$points, horiz = TRUE, names.arg = d$label, las = 1, border = NA, col = col, main = i, xlab = "Points",
                            cex.names = 0.85, xlim = c(min(0, b$points), max(b$points) * 1.15))
    graphics::text(pmax(d$points, 0), at, d$points, pos = 4, cex = 0.85, xpd = TRUE)
  }
  invisible(x)
}
