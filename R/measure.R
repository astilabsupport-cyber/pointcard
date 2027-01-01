#' Measure accuracy
#'
#' @param y Outcomes: 0 and 1, or `FALSE` and `TRUE`.
#' @param prob Predicted probabilities of the event.
#' @return `performance()` returns a one-row data frame with `auc`, `gini`, `ks`
#'   (largest gap between the two outcome groups) and `brier` (mean squared
#'   error, lower is better). `auc()` returns one number.
#' @export
#' @examples
#' card <- pointcard(accounts[1:4000, ], "default", c("status", "avg_payment"))
#' test <- accounts[4001:6000, ]
#' performance(test$default, predict(card, test))
performance <- function(y, prob) {
  y <- check_pair(y, prob)
  a <- auc(y, prob)
  g <- sort(unique(prob))
  ks <- max(abs(stats::ecdf(prob[y == 1])(g) - stats::ecdf(prob[y == 0])(g)))
  data.frame(n = length(y), event_rate = mean(y), auc = a, gini = 2 * a - 1, ks = ks, brier = mean((prob - y)^2))
}

#' @rdname performance
#' @export
auc <- function(y, prob) {
  y <- check_pair(y, prob)
  r <- rank(prob)
  n1 <- sum(y == 1)
  n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' Compare predicted with actual event rates
#'
#' @inheritParams performance
#' @param groups Number of equal-sized groups, ordered by predicted risk. Tied
#'   predictions stay together, so there may be fewer.
#' @return A data frame with the mean predicted and actual rate in each group.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", c("status", "avg_payment"))
#' calibration(accounts$default, predict(card, accounts), groups = 5)
calibration <- function(y, prob, groups = 10) {
  y <- check_pair(y, prob)
  check_number(groups, "groups", 1, Inf)
  g <- ceiling(rank(prob) / length(prob) * groups)
  out <- data.frame(n = as.integer(table(g)), predicted = as.numeric(tapply(prob, g, mean)), actual = as.numeric(tapply(y, g, mean)))
  cbind(group = seq_len(nrow(out)), out)
}

#' Find the cheapest cut-off
#'
#' Finds the probability above which acting on a case costs least, given what
#' each kind of mistake costs.
#'
#' @inheritParams performance
#' @param cost_miss Cost of not acting on a case that turns out to be an event.
#' @param cost_false_alarm Cost of acting on a case that turns out not to be.
#' @return A one-row data frame: the `cutoff` (act when the probability is at or
#'   above it), the average `cost` per case, and the `flagged`, `caught` and
#'   `correct` shares. A `cutoff` of `Inf` means it is cheapest never to act.
#'
#'   Choose the cut-off on different data from the data used to report results,
#'   or the results will look too good.
#' @export
#' @examples
#' card <- pointcard(accounts[1:4000, ], "default", c("status", "avg_payment"))
#' test <- accounts[4001:6000, ]
#' best_cutoff(test$default, predict(card, test), cost_miss = 5)
best_cutoff <- function(y, prob, cost_miss = 5, cost_false_alarm = 1) {
  y <- check_pair(y, prob)
  check_number(cost_miss, "cost_miss", 0, Inf)
  check_number(cost_false_alarm, "cost_false_alarm", 0, Inf)
  at <- c(sort(unique(prob)), Inf)
  cost <- vapply(at, function(t) mean(ifelse(prob >= t, (1 - y) * cost_false_alarm, y * cost_miss)), numeric(1))
  i <- which.min(cost)
  flag <- prob >= at[i]
  data.frame(cutoff = at[i], cost = cost[i], flagged = mean(flag), caught = sum(flag & y == 1) / sum(y),
             correct = if (any(flag)) mean(y[flag]) else NA_real_)
}

#' Compare results between groups of people
#'
#' Use this to check whether a scorecard treats groups differently, including
#' groups that were never used for scoring.
#'
#' @inheritParams performance
#' @param group The group each row belongs to, such as sex or age band.
#' @param cutoff Cases at or above this probability are flagged.
#' @return A data frame with one row per group: its size, actual `event_rate`,
#'   mean `predicted` risk, share `flagged`, share of events `caught`, and
#'   `false_alarms`, the share of non-events that were flagged.
#'
#'   The function measures differences. Whether they are acceptable is a
#'   judgement about policy and law that it cannot make.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", c("status", "months_late", "avg_payment"))
#' audit(accounts$default, predict(card, accounts), accounts$sex, cutoff = 0.2)
audit <- function(y, prob, group, cutoff) {
  y <- check_pair(y, prob, both = FALSE)
  check_number(cutoff, "cutoff", 0, Inf)
  if (length(group) != length(y)) stop("`group` must have one value per row.", call. = FALSE)
  group <- addNA(factor(group), ifany = TRUE)
  levels(group)[is.na(levels(group))] <- "missing"
  flag <- prob >= cutoff
  by <- function(v, keep = TRUE) as.numeric(tapply(ifelse(rep_len(keep, length(v)), v, NA), group, mean, na.rm = TRUE))
  clean <- function(v) ifelse(is.nan(v), NA_real_, v)
  data.frame(group = levels(group), n = as.integer(table(group)), event_rate = by(y), predicted = by(prob), flagged = by(flag),
             caught = clean(by(flag, y == 1)), false_alarms = clean(by(flag, y == 0)))
}

#' Measure drift
#'
#' The population stability index compares the scores a model was built on with
#' the scores it sees now.
#'
#' @param expected Scores or probabilities from when the scorecard was built.
#' @param actual Recent scores or probabilities.
#' @param groups Number of groups to compare.
#' @return One number. A common rule of thumb reads below 0.1 as stable and above
#'   0.25 as a large change.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", c("status", "avg_payment"))
#' score <- predict(card, accounts, type = "score")
#' psi(score[1:3000], score[3001:6000])
psi <- function(expected, actual, groups = 10) {
  for (v in list(expected, actual)) if (!is.numeric(v) || !length(v) || anyNA(v)) stop("Scores must be numbers without missing values.", call. = FALSE)
  check_number(groups, "groups", 2, Inf)
  br <- unique(stats::quantile(expected, seq(0, 1, length.out = groups + 1), names = FALSE))
  br <- if (length(br) < 3) c(-Inf, br[1], Inf) else c(-Inf, br[-c(1, length(br))], Inf)
  share <- function(v) {
    k <- tabulate(cut(v, br, labels = FALSE), length(br) - 1) + 0.5
    k / sum(k)
  }
  e <- share(expected)
  a <- share(actual)
  sum((a - e) * log(a / e))
}
