#' Annual Energy Production (AEP)
#' 
#' @description 
#' Calculate annual energy production of single turbine with a given Weibull distribution
#' 
#' @param t a wind turbine object, must have a power curve defined
#' @param c scale parameter 
#' @param k shape parameter 
#' @param istep integreation step
#' 
#' @return Function returns an annual energy production (MWh) of a single turbine
#' 
#' @export
c_aep <- function(t, c, k, istep, ...) {
  UseMethod("c_aep")
}

#' @export
c_aep.default <- function(t = NULL, c = 5.64, k = 2.0, istep = 0.01) {

  # check a turbine input
  if (is.null(t) | !is_c_turbine(t)) {
    stop("cefiro package error: incorrect turbine object!", call. = FALSE)
  }
  # check scale parameter
  if (is.null(c) | is.character(c) | c <= 0) {
    stop("cefiro package error: incorrect c value!", call. = FALSE)
  } 
  # check scale parameter
  if (is.null(k) | is.character(k) | k <= 0) {
    stop("cefiro package error: incorrect k value!", call. = FALSE)
  } 
  # check istep parameter
  if (is.null(istep) | is.character(istep) | istep <= 0 | istep >= 1) {
    stop("cefiro package error: incorrect istep value!", call. = FALSE)
  } 
  
  #energy <- 0.0
  resp <- .C("calculate_aep_c",
             n = as.integer(length(t$p)),
             c = as.double(c), k = as.double(k),
             ws = as.double(t$ws),
             p = as.double(t$p), 
             istep = as.double(istep),
             #energy = as.double(energy))
             energy = as.double(0.0))
  #energy <- resp$energy             
  
  structure(list(name = t$name,  producer = t$producer, model = t$model,
                 power = t$power, diameter = t$diameter,
                 class_IEC = t$class_IEC, subclass_IEC = t$subclass_IEC,
                 hh = t$hh, cut_in = t$cut_in, cut_out = t$cut_out, ro = t$ro,
                 yearly_mean_wind_speed = cefiro::c_weibull(c = c, k = k, ro = 1.225)$mean_wind_speed,
                 AEP = resp$energy,
                 CF = (resp$energy / (t$power / 1000 * 8760)) * 100),
            class = "c_aep")
}

#' @export
print.c_aep <- function(x, ...) {
  if (!is_c_aep(x)) {
    stop("cefiro package error: Invalid input format! Argument is not a c_aep.", call. = FALSE)
  }
  
  cat("Wind turbine name: ", x$name, "\n")
  cat("Producer: ", x$producer, "\n")
  cat("Model: ", x$model, "\n")
  cat(sprintf("Nominal power: %.2f MW\n", x$power/1000), sep = "")
  cat(sprintf("Rotor diameter: %.2f m\n", x$diameter), sep = "")
  cat(sprintf("Hub height: %.2f m\n", x$hh), sep = "")
  cat(sprintf("Cut-in wind speed: %.2f m/s\n", x$cut_in), sep = "")
  cat(sprintf("Cut-out wind speed: %.2f m/s\n", x$cut_out), sep = "")
  cat("IEC Class: ", x$class_IEC, "\n")
  cat("IEC Subclass: ", x$subclass_IEC, "\n")
  cat(sprintf("Air density: %.3f kg/m3\n", x$ro), sep = "")
  cat("------------------------------\n")
  cat(sprintf("Yearly mean wind speed: %.2f m/s\n", x$yearly_mean_wind_speed), sep ="")
  cat(sprintf("Annual Energy Production: %.2f MWh/a\n", x$AEP), sep = "")
  cat(sprintf("Capacity Factor: %.2f", x$CF), "%\n", sep = "")
}


#' Test if the object is a c_aep
#'
#' @description
#' This function returns `TRUE` for c_aep,
#' and `FALSE` for all other objects.
#'
#' @param x An object
#'
#' @return `TRUE` if the object inherits from the `c_aep` class.
#'
#' @export
is_c_aep <- function(x) {
  inherits(x, "c_aep")
}