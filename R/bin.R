# Internal binning helpers ------------------------------------------------

# Merge adjacent groups of a numeric feature until every group is large enough
# and, if asked, the event rate moves in one direction.
numeric_breaks <- function(x, y, max_bins, min_share, monotonic) {
  cuts <- unique(stats::quantile(x, seq(0, 1, length.out = max_bins + 1), names = FALSE, type = 1))
  # Counts and other tied variables: start from the distinct values instead.
  if (length(unique(x)) <= 12) cuts <- sort(unique(x))
  inner <- setdiff(cuts, max(x))
  direction <- if (length(inner)) sign(stats::cor(x, y, method = "spearman")) else 0
  repeat {
    if (!length(inner)) return(c(-Inf, Inf))
    bin <- cut(x, c(-Inf, inner, Inf))
    n <- tabulate(bin, nlevels(bin))
    rate <- as.numeric(tapply(y, bin, mean))
    small <- which(n < min_share * length(x))
    if (length(small)) {
      i <- small[which.min(n[small])]
      near <- intersect(c(i - 1, i + 1), seq_along(n))
      inner <- inner[-min(i, near[which.min(abs(rate[near] - rate[i]))])]
      next
    }
    step <- diff(rate)
    if (monotonic && any(step * direction <= 0)) {
      inner <- inner[-which.min(step * direction)]
      next
    }
    if (length(n) > max_bins) {
      inner <- inner[-which.min(abs(step))]
      next
    }
    return(c(-Inf, inner, Inf))
  }
}

# Group the values of a text feature: rare values together, then the most
# alike groups, until at most max_bins remain.
level_groups <- function(x, y, max_bins, min_share) {
  n <- table(x)
  rare <- names(n)[n < min_share * length(x)]
  groups <- as.list(setdiff(names(n), rare))
  if (length(rare)) groups <- c(groups, list(rare))
  rate <- function(g) mean(y[x %in% g])
  repeat {
    r <- vapply(groups, rate, numeric(1))
    groups <- groups[order(r)]
    if (length(groups) <= max_bins) return(groups)
    i <- which.min(diff(sort(r)))
    groups <- c(groups[-c(i, i + 1)], list(c(groups[[i]], groups[[i + 1]])))
  }
}

woe_columns <- function(tab) {
  good <- tab$n - tab$events
  # Adding 0.5 keeps the value finite when a group has only one outcome.
  pg <- (good + 0.5) / sum(good + 0.5)
  pb <- (tab$events + 0.5) / sum(tab$events + 0.5)
  tab$event_rate <- tab$events / tab$n
  tab$woe <- log(pg / pb)
  tab$iv <- (pg - pb) * tab$woe
  tab
}

bin_feature <- function(x, y, max_bins, min_share, monotonic) {
  gone <- is.na(x)
  if (is.numeric(x)) {
    br <- numeric_breaks(x[!gone], y[!gone], max_bins, min_share, monotonic)
    id <- cut(x, br, labels = FALSE)
    k <- length(br) - 1
    lo <- trim_number(br[-length(br)])
    hi <- trim_number(br[-1])
    label <- if (k == 1) "any value" else
      c(paste("up to", hi[1]), if (k > 2) paste(lo[2:(k - 1)], "to", hi[2:(k - 1)]), paste("above", lo[k]))
    # Counts read better as "1" than as "0 to 1".
    seen <- unique(x[!gone])
    if (k > 1 && length(seen) <= 12 && all(seen == round(seen))) {
      from <- trim_number(br[2:k] + 1)
      label <- c(paste(hi[1], "or less"), if (k > 2) ifelse(from[-(k - 1)] == hi[2:(k - 1)], hi[2:(k - 1)], paste(from[-(k - 1)], "to", hi[2:(k - 1)])),
                 paste(from[k - 1], "or more"))
    }
    tab <- data.frame(label = label, lower = br[-length(br)], upper = br[-1])
    tab$levels <- rep(list(NULL), k)
  } else {
    x <- as.character(x)
    gr <- level_groups(x[!gone], y[!gone], max_bins, min_share)
    id <- rep(seq_along(gr), lengths(gr))[match(x, unlist(gr))]
    tab <- data.frame(label = vapply(gr, short_list, ""), lower = NA_real_, upper = NA_real_)
    tab$levels <- gr
  }
  tab$missing <- FALSE
  if (any(gone)) {
    extra <- data.frame(label = "missing", lower = NA_real_, upper = NA_real_, missing = TRUE)
    extra$levels <- list(NULL)
    tab <- rbind(tab, extra[names(tab)])
    id[gone] <- nrow(tab)
  }
  tab$n <- tabulate(id, nrow(tab))
  tab$events <- as.numeric(tapply(y, factor(id, seq_len(nrow(tab))), sum))
  woe_columns(tab)
}

# Which group does each value fall in? NA means "not seen when fitting".
bin_id <- function(x, tab) {
  numeric_bins <- which(!is.na(tab$upper))
  if (length(numeric_bins)) {
    id <- findInterval(x, tab$upper[numeric_bins[-length(numeric_bins)]], left.open = TRUE) + 1L
  } else {
    id <- rep(seq_len(nrow(tab)), lengths(tab$levels))[match(as.character(x), unlist(tab$levels))]
  }
  id[is.na(x)] <- if (any(tab$missing)) which(tab$missing) else NA_integer_
  id
}

trim_number <- function(x) {
  vapply(x, function(v) format(signif(v, 4), big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE), "")
}
short_list <- function(x, n = 3) {
  if (length(x) > n) paste0(paste(x[seq_len(n)], collapse = ", "), " +", length(x) - n, " more") else paste(x, collapse = ", ")
}
