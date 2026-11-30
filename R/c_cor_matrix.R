#' Correlation matrix
#'
#' @description
#' Generate a correlation matrix for wind speed, direction or other signals
#'
#' @param cx c_mseries object with data and information about wind measurement\cr
#' or a numeric vector.
#' @param type character, type of sensors to correlate: 
#' \itemize{
#' \item"wind"
#' \item "direction"
#' \item "temperature"
#' \item "pressure"
#' \item "humidity"
#' }
#' 
#' @importFrom magrittr %>%
#' 
#' @return data frame with correlaiton matrix
#' 
#' @examples
#' \dontrun{
#' c_cor_matrix(cx, "wind")
#' c_cor_matrix(cx, "direction")
#' }
#' 
#' @export
c_cor_matrix <- function(cx = NULL, type = "wind") {
  # check if cx is c_mseries object
  if (!is_c_mseries(cx))  {
    stop("cefiro package error: Invalid input format! Argument is not c_mseries object.",
         call. = FALSE)
  }
  if (is.null(type) | !(type %in% c("wind", "direction", "temperature","pressure", "humidity"))) {
    stop("cefiro package error: Invalid type to correlate!",
         call. = FALSE)  
  }
  
  if (type == "wind" & length(cx$wind_speed)) {
    signal_names <- names(cx$wind_speed)
  } else if (type == "direction" & length(cx$wind_dir)) {
    signal_names <- names(cx$wind_dir)
  } else if (type == "temperature" & length(cx$temp)) {
    signal_names <- names(cx$temp)
  } else if (type == "pressure" & length(cx$pressure)) {
    signal_names <- names(cx$pressure)
  } else if (type == "humidity" & length(cx$humidity)) {
    signal_names <- names(cx$humidity)
  } else {
    return("Nothing to correlate!")
  }
  
  # dout <- data.frame(cx$mdata[, signal_names], row.names = NULL) %>% 
  #   tidyr::drop_na()
  # dout <- stats::cor(dout)
  
  first <- TRUE
  df <- data.frame(cx$mdata[, signal_names], row.names = NULL)
  #signal_names <- names(cx$wind_speed)
  for (j in 1:length(signal_names)) {
    dw <- data.frame(c1 = 1, row.names = signal_names[j])
    f1 <- df[, signal_names[j]]
    for (i in 1:length(signal_names)) {
      f2 <- df[, signal_names[i]]
      cor_model <- stats::lm(f1 ~ f2 )
      r2 <- suppressWarnings(summary(cor_model)$r.square)
      dw <- cbind(dw, r2)  
    }
    if (first) {
      dout <- dw
      first <- FALSE
    } else {
      dout <- rbind(dout, dw)
    }
  }
  dout <- dout[,2:ncol(dout)]
  colnames(dout) <- row.names(dout)
  
  return(dout)
}
