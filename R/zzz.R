.onLoad <- function(...) {
  options(xts_check_TZ = FALSE)
}

.onunLoad <- function(...) {
  options(xts_check_TZ = TRUE)
}