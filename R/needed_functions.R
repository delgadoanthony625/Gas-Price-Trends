avg_price <- function(data) {
  mean(data$price, na.rm = TRUE)
}