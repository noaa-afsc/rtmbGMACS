#' Log-density of a lognormal prior
#'
#' Evaluates a lognormal log-density parameterized by its arithmetic-scale mean
#' and coefficient of variation.
#'
#' @param x param: Numeric vector of values at which to evaluate the prior.
#' @param mean data: Positive arithmetic-scale mean of the distribution.
#' @param cv data: Nonnegative arithmetic-scale coefficient of variation.
#'
#' @return A numeric vector of log-density values with the same length as `x`.
#' @keywords rtmbFunction
#' @export
#'
#' @examples
#' prior_lognormal(x = 10, mean = 12, cv = 0.2)
prior_lognormal<-function(x,mean,cv){
  logsd = sqrt(log(1.0+cv^2));
  logmn = log(mean)-(logsd^2)/2;
  return(dlnorm(x,logmn,logsd,log=TRUE));
}