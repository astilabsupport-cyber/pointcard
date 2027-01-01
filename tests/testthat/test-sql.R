run_sql <- function(k, d, ...) {
  skip_if_not_installed("RSQLite")
  db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(db))
  has_exp <- tryCatch(!is.null(DBI::dbGetQuery(db, "SELECT EXP(1)")), error = function(e) FALSE)
  if (!has_exp) skip("This SQLite has no EXP()")
  DBI::dbWriteTable(db, "my table", d)
  DBI::dbGetQuery(db, unclass(as_sql(k, "my table", ...)))
}
test_that("the database gives the same scores as R", {
  out <- run_sql(card, cbind(id = seq_len(nrow(test)), test), keep = "id")
  out <- out[order(out$id), ]
  expect_equal(out$score, predict(card, test, type = "score"))
  expect_equal(out$probability, predict(card, test), tolerance = 1e-12)
})
test_that("awkward names, quotes and unseen values survive", {
  set.seed(5)
  d <- data.frame(a = sample(c("it's", "say \"hi\"", "ok"), 2000, TRUE), b = rnorm(2000))
  d$y <- rbinom(2000, 1, stats::plogis(-1 + (d$a == "it's") * 2 + d$b))
  names(d)[1:2] <- c("the \"text\" col", "select")
  k <- pointcard(d, "y")
  expect_length(k$tables, 2)
  new <- rbind(d, stats::setNames(data.frame("new", 0, 1), names(d)), stats::setNames(data.frame(NA, NA, 1), names(d)))
  expect_equal(run_sql(k, new)$score, suppressWarnings(predict(k, new, type = "score")))
})
test_that("the query prints as SQL", {
  expect_output(print(as_sql(card, "t")), "^SELECT score")
  expect_error(as_sql(card, ""), "`table`")
})
