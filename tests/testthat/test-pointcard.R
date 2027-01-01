test_that("risk moves in one direction and points move the other way", {
  for (f in c("months_late", "credit_limit", "utilisation", "avg_payment")) {
    b <- bins(card, f)
    b <- b[b$label != "missing", ]
    step <- diff(b$event_rate)
    expect_true(all(step > 0) || all(step < 0), info = f)
    expect_true(all(diff(b$points) * step <= 0), info = f)
  }
})

test_that("every row is counted once in each feature", {
  b <- bins(card)
  expect_true(all(tapply(b$n, b$feature, sum) == nrow(train)))
  expect_equal(bins(card, "avg_payment")$n[bins(card, "avg_payment")$label == "missing"], sum(is.na(train$avg_payment)))
})

test_that("group statistics match a direct calculation", {
  b <- bins(card, "status")
  late <- train$status == "2+ months late"
  i <- which(b$label == "2+ months late")
  expect_equal(b$event_rate[i], mean(train$default[late]))
  good <- tapply(1 - train$default, train$status, sum) + 0.5
  bad <- tapply(train$default, train$status, sum) + 0.5
  expect_equal(b$woe[i], log((good / sum(good)) / (bad / sum(bad)))[["2+ months late"]])
})

test_that("coefficients match glm()", {
  W <- as.data.frame(lapply(stats::setNames(features, features), function(f) card$tables[[f]]$woe[bin_id(train[[f]], card$tables[[f]])]))
  fit <- stats::glm(train$default ~ ., data = W, family = stats::binomial())
  expect_equal(unname(card$coefficients), unname(stats::coef(fit)[names(card$coefficients)]), tolerance = 1e-6)
})

test_that("the points scale means what it says", {
  expect_equal(to_probability(card, 600), 1 / 21)
  expect_equal(to_probability(card, 640), 1 / 41)
  other <- pointcard(train, "default", features, base_score = 500, base_odds = 50, pdo = 20)
  expect_equal(to_probability(other, 500), 1 / 51)
  expect_equal(predict(other, test), predict(card, test), tolerance = 0.05)
})

test_that("score, points and probability agree, and reasons add up", {
  P <- predict(card, test, type = "points")
  s <- predict(card, test, type = "score")
  expect_equal(rowSums(P), s)
  expect_equal(predict(card, test), to_probability(card, s))
  r <- reasons(card, test[1:50, ], n = 10)
  best <- sum(vapply(card$tables, function(t) max(t$points), 0))
  lost <- tapply(r$points_lost, factor(r$row, 1:50), sum, default = 0)
  expect_equal(as.numeric(best - lost), s[1:50])
  expect_true(all(tapply(r$points_lost, r$row, function(v) all(diff(v) <= 0))))
})

test_that("unseen and missing values get average points, with a warning", {
  new <- data.frame(status = c("moved away", NA), avg_payment = NA)
  small <- pointcard(train, "default", c("status", "avg_payment"))
  expect_warning(P <- predict(small, new, type = "points"), "status")
  expect_equal(P[, "status"], rep(small$neutral, 2))
  expect_equal(P[, "avg_payment"], rep(with(bins(small, "avg_payment"), points[label == "missing"]), 2))
  expect_warning(r <- reasons(small, new), "not seen")
  expect_true("not seen when fitting" %in% r$group)
})

test_that("values beyond the training range use the end groups", {
  small <- pointcard(train, "default", c("status", "avg_payment"))
  b <- bins(small, "avg_payment")
  b <- b[b$label != "missing", ]
  P <- predict(small, data.frame(status = "on time", avg_payment = c(-1e9, Inf)), type = "points")
  expect_equal(unname(P[, "avg_payment"]), b$points[c(1, nrow(b))])
})

test_that("settings are respected", {
  expect_true(all(table(bins(pointcard(train, "default", features, max_bins = 3))$feature) <= 4))
  b <- bins(pointcard(train, "default", features, min_share = 0.2))
  numbers <- b[b$feature != "status" & b$label != "missing", ]
  expect_true(all(numbers$n >= 0.2 * 3800))
  set.seed(3)
  u <- data.frame(x = runif(4000, -1, 1))
  u$y <- rbinom(4000, 1, 0.1 + 0.6 * u$x^2)
  rate <- diff(bins(pointcard(u, "y", monotonic = FALSE))$event_rate)
  expect_true(any(rate > 0) && any(rate < 0))
})

test_that("useless, constant and duplicate features are dropped with a reason", {
  d <- train[c("status", "default")]
  set.seed(1)
  d$noise <- rnorm(nrow(d))
  d$same <- 1
  d$copy <- d$status
  k <- pointcard(d, "default")
  expect_length(k$tables, 1)
  expect_setequal(k$dropped$feature, c("noise", "same", setdiff(c("status", "copy"), names(k$tables))))
  expect_error(pointcard(d, "default", "noise"), "No feature separates")
})

test_that("text features with many values are combined", {
  set.seed(2)
  d <- data.frame(city = sample(c(LETTERS, letters), 5000, TRUE, prob = c(rep(5, 10), rep(0.1, 42))))
  d$y <- rbinom(5000, 1, ifelse(d$city %in% LETTERS[1:5], 0.5, 0.1))
  k <- pointcard(d, "y", max_bins = 4)
  expect_lte(nrow(bins(k)), 4)
  expect_setequal(unlist(k$tables$city$levels), unique(d$city))
  f <- transform(d, city = factor(city))
  expect_equal(predict(pointcard(f, "y", max_bins = 4), f), predict(k, d))
})

test_that("TRUE/FALSE outcomes and features work", {
  d <- data.frame(late = train$months_late > 0, y = train$default == 1)
  k <- pointcard(d, "y")
  expect_equal(nrow(bins(k)), 2)
  expect_gt(predict(k, data.frame(late = TRUE)), predict(k, data.frame(late = FALSE)))
})

test_that("bad input is refused clearly", {
  expect_error(pointcard(1, "y"), "data frame")
  expect_error(pointcard(train, "nope"), "`outcome`")
  expect_error(pointcard(train, "default", "nope"), "Missing columns: nope")
  expect_error(pointcard(train, "default", "default"), "must not include")
  expect_error(pointcard(train, "months_late"), "only 0 and 1")
  expect_error(pointcard(train[train$default == 1, ], "default"), "both events")
  expect_error(pointcard(train, "default", min_share = 0.9), "`min_share`")
  expect_error(pointcard(transform(train, d = Sys.Date()), "default"), "Feature `d`")
  expect_error(predict(card, test["status"]), "Missing columns")
  expect_error(predict(card, transform(test, credit_limit = "high")), "must hold numbers")
  expect_error(bins(card, "nope"), "Not in the scorecard")
  expect_error(bins(1), "pointcard")
})

test_that("print and plot run and return the scorecard", {
  expect_output(out <- withVisible(print(card)), "More points means less risk")
  expect_false(out$visible)
  pdf(NULL)
  on.exit(dev.off())
  expect_identical(plot(card), card)
})

test_that("labels describe the values in each group", {
  expect_equal(bins(card, "months_late")$label, c("0 or less", "1", "2", "3 or more"))
  d <- data.frame(x = rep(c(1, 2, 3, 4, 5, 6), each = 200), y = rep(c(0, 1), c(700, 500)))
  d$y[c(1:20, 401:480)] <- 1
  expect_match(bins(pointcard(d, "y", max_bins = 3))$label, "^[0-9]( to [0-9]| or less| or more)?$")
  expect_match(bins(card, "credit_limit")$label[2], "^[0-9,]+ to [0-9,]+$")
})
