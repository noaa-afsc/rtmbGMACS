#--population processes

#' Calculate weight at size
#'
#' Calculates weight at each size using an exponential allometric relationship.
#'
#' @param z data: Numeric vector of sizes.
#' @param params param: Numeric vector containing the scale coefficient and
#'   exponential rate, in that order.
#'
#' @return A numeric vector of weights with the same length as `z`.
#' @keywords rtmbFunction
#' @export
#'
#' @examples
#' # w = a*exp(b*log(z));
#' allom_w_at_z(z = c(50, 75, 100), params = c(0.01, 0.03))
allom_w_at_z<-function(z,params){
  w = params[1]*exp(params[2]*log(z));
  return(w);
}

