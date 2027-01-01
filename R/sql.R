#' Export a scorecard as SQL
#'
#' Writes a query that scores a database table, so the scorecard can run where
#' the data lives, without R.
#'
#' @param card A scorecard from [pointcard()].
#' @param table Name of the table to score.
#' @param keep Columns to return next to the score, such as an ID.
#' @return The query as one string, with class `pointcard_sql` so that it prints
#'   readably. Its columns are `keep`, `score` and `probability`.
#'
#'   The query uses standard SQL (`CASE` and `EXP`). Names are wrapped in double
#'   quotes, which MySQL accepts only in `ANSI_QUOTES` mode.
#' @export
#' @examples
#' card <- pointcard(accounts, "default", c("status", "avg_payment"))
#' as_sql(card, "customers", keep = "customer_id")
as_sql <- function(card, table, keep = character()) {
  check_card(card)
  if (!is.character(table) || length(table) != 1 || is.na(table) || !nzchar(table)) stop("`table` must be one table name.", call. = FALSE)
  if (!is.character(keep) || anyNA(keep)) stop("`keep` must hold column names.", call. = FALSE)
  id <- function(x) paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\"")
  text <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
  # 17 digits reproduce a number exactly.
  num <- function(x) formatC(x, digits = 17, format = "g", width = 1)
  one <- function(f) {
    t <- card$tables[[f]]
    col <- id(f)
    null_points <- if (any(t$missing)) t$points[t$missing] else card$neutral
    t <- t[!t$missing, ]
    lines <- sprintf("WHEN %s IS NULL THEN %d", col, null_points)
    if (!anyNA(t$upper)) {
      last <- nrow(t)
      if (last > 1) lines <- c(lines, sprintf("WHEN %s <= %s THEN %d", col, num(t$upper[-last]), t$points[-last]))
      other <- t$points[last]
    } else {
      lines <- c(lines, sprintf("WHEN %s IN (%s) THEN %d", col, vapply(t$levels, function(l) paste(text(l), collapse = ", "), ""), t$points))
      other <- card$neutral
    }
    paste0("    CASE ", paste(lines, collapse = "\n         "), "\n         ELSE ", other, " END")
  }
  cols <- if (length(keep)) paste0(paste(id(keep), collapse = ", "), ", ") else ""
  sql <- paste0("SELECT ", cols, "score,\n  1.0 / (1.0 + EXP((score - ", num(card$offset), ") / ", num(card$factor), ")) AS probability\n",
                "FROM (\n  SELECT ", if (length(keep)) paste0(paste(id(keep), collapse = ", "), ",") else "", "\n",
                paste(vapply(names(card$tables), one, ""), collapse = "\n  +\n"), " AS score\n  FROM ", id(table), "\n) AS scored")
  structure(sql, class = "pointcard_sql")
}

#' @export
print.pointcard_sql <- function(x, ...) {
  cat(unclass(x), "\n", sep = "")
  invisible(x)
}
