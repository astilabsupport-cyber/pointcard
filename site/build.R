# Run from the package root: Rscript site/build.R
# Fits every combination the page offers, so all results shown are real R output.
pkgload::load_all(".", quiet = TRUE)
train <- accounts[1:4000, ]; test <- accounts[4001:6000, ]
feats <- c("status", "months_late", "avg_payment", "credit_limit", "utilisation")
order_bins <- function(t) if (all(is.na(t$upper))) match(c("on time", "1 month late", "2+ months late"), t$label) else seq_len(nrow(t))
groups <- list(); fits <- list()
for (mono in c(TRUE, FALSE)) for (k in c(3, 5, 8)) for (m in 1:31) {
  use <- feats[bitwAnd(m, 2^(0:4)) > 0]
  card <- tryCatch(pointcard(train, "default", use, max_bins = k, monotonic = mono), error = function(e) NULL)
  key <- paste(m, k, as.integer(mono), sep = "-")
  if (is.null(card)) { fits[[key]] <- list(auc = NULL); next }
  ord <- lapply(card$tables, function(t) { i <- order_bins(t); i[!is.na(i)] })
  for (f in names(card$tables)) {
    t <- card$tables[[f]][ord[[f]], ]
    groups[[paste(f, k, as.integer(mono), sep = "-")]] <- list(label = I(t$label), rate = I(round(t$event_rate, 4)), n = I(t$n))
  }
  fits[[key]] <- list(auc = round(auc(test$default, predict(card, test)), 4), offset = card$offset, factor = card$factor,
    points = Map(function(t, i) I(t$points[i]), card$tables, ord), dropped = I(card$dropped$feature))
}
sql <- unclass(as_sql(pointcard(train, "default", c("status", "months_late")), "customers", keep = "customer_id"))
data <- jsonlite::toJSON(list(features = feats, groups = groups, fits = fits, sql = sql), auto_unbox = TRUE, digits = NA, null = "null")
html <- paste(readLines("site/template.html", encoding = "UTF-8"), collapse = "\n")
html <- sub("/*__FONT__*/", paste(readLines("site/figtree.css"), collapse = "\n"), html, fixed = TRUE)
writeLines(sub("/*__DATA__*/", gsub("</", "<\\/", data, fixed = TRUE), html, fixed = TRUE), "site/index.html", useBytes = TRUE)
pkgload::load_all(".", quiet = TRUE)
rmarkdown::render("vignettes/pointcard.Rmd", output_file = "guide.html", output_dir = "site", quiet = TRUE,
                  output_format = rmarkdown::html_document(theme = "cosmo", toc = TRUE, toc_float = TRUE, mathjax = NULL))
