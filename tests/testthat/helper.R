features <- c("status", "months_late", "credit_limit", "utilisation", "avg_payment")
train <- accounts[1:4000, ]
test <- accounts[4001:6000, ]
card <- pointcard(train, "default", features)
