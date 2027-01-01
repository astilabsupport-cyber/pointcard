check_number <- function(x, name, min, max, open = FALSE) {
  ok <- is.numeric(x) && length(x) == 1 && !is.na(x) && x <= max && (if (open) x > min else x >= min)
  if (!ok) {
    limits <- if (is.finite(max)) paste(" between", min, "and", max) else if (is.finite(min)) paste(if (open) " above" else " of at least", min) else ""
    stop("`", name, "` must be one number", limits, ".", call. = FALSE)
  }
}
check_columns <- function(data, wanted) {
  gone <- setdiff(wanted, names(data))
  if (length(gone)) stop("Missing columns: ", paste(gone, collapse = ", "), call. = FALSE)
}
check_outcome <- function(y, both = TRUE) {
  if (!(is.numeric(y) || is.logical(y)) || anyNA(y) || !all(y %in% 0:1)) {
    stop("The outcome must hold only 0 and 1, or FALSE and TRUE, with no missing values.", call. = FALSE)
  }
  if (both && length(unique(y)) < 2) stop("The outcome must contain both events and non-events.", call. = FALSE)
  as.numeric(y)
}
check_pair <- function(y, prob, both = TRUE) {
  y <- check_outcome(y, both)
  if (!is.numeric(prob) || length(prob) != length(y) || anyNA(prob)) stop("`prob` must hold one number per outcome, with no missing values.", call. = FALSE)
  y
}
check_card <- function(card) if (!inherits(card, "pointcard")) stop("`card` must come from pointcard().", call. = FALSE)
