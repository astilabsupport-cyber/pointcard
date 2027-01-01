# Run from the package root. Source file: see ?accounts.
raw <- read.csv("https://huggingface.co/datasets/scikit-learn/credit-card-clients/resolve/main/UCI_Credit_Card.csv")
raw <- raw[!duplicated(raw[-1]), ]
set.seed(2027)
d <- raw[sample(nrow(raw), 6000), ]
pay <- pmax(as.matrix(d[c("PAY_0", paste0("PAY_", 2:6))]), 0)
accounts <- data.frame(
  status = c("on time", "1 month late", "2+ months late")[pmin(pay[, 1], 2) + 1],
  months_late = as.integer(rowSums(pay > 0)),
  credit_limit = d$LIMIT_BAL,
  utilisation = round(pmax(d$BILL_AMT1, 0) / d$LIMIT_BAL, 4),
  avg_payment = round(rowMeans(d[paste0("PAY_AMT", 1:6)])),
  sex = c("men", "women")[d$SEX],
  default = as.integer(d$default.payment.next.month)
)
accounts$avg_payment[sample(6000, 300)] <- NA
save(accounts, file = "data/accounts.rda", compress = "xz", version = 2)
