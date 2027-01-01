#' @keywords internal
"_PACKAGE"

#' Credit card accounts
#'
#' A random sample of 6,000 credit card accounts in Taiwan, April to September
#' 2005, for examples and testing.
#'
#' Two columns were changed to make the examples more useful: `status` was
#' turned into text, and 5% of `avg_payment` was removed at random to show how
#' missing values are handled.
#'
#' @format A data frame with 6,000 rows and 7 columns:
#' \describe{
#'   \item{status}{Latest repayment status: `"on time"`, `"1 month late"` or `"2+ months late"`.}
#'   \item{months_late}{Number of late months in the last six.}
#'   \item{credit_limit}{Credit limit in New Taiwan dollars.}
#'   \item{utilisation}{Latest balance as a share of the limit.}
#'   \item{avg_payment}{Average monthly payment in New Taiwan dollars, with missing values.}
#'   \item{sex}{`"men"` or `"women"`. For auditing results, not for scoring.}
#'   \item{default}{1 if the next payment was missed, otherwise 0.}
#' }
#' @source Yeh, I. C. (2009). Default of Credit Card Clients. UCI Machine
#'   Learning Repository. Distributed under CC0 at
#'   <https://huggingface.co/datasets/scikit-learn/credit-card-clients>.
"accounts"
