#' Log-density value for a "none" prior
#'
#' Evaluates a lognormal log-density parameterized by its arithmetic-scale mean
#' and coefficient of variation.
#'
#' @param x param: Numeric vector of values at which to evaluate the prior.
#' @param p1 data: ignored.
#' @param p2 data: ignored.
#'
#' @return 0 values with the same length as `x`.
#' 
#' @details The returned value should be \bold{subtracted} when minimizing an objective function.
#' @keywords rtmbFunction, priors
#' @export
#'
#' @examples
#' prior_none(x = 10, p1=12, p2=0.2)
prior_none<-function(x,p1=0,p2=1){
  return(RTMB::AD(0.0));
}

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
#' 
#' @details The returned value should be \bold{subtracted} when minimizing an objective function.
#' @keywords rtmbFunction, priors
#' @export
#'
#' @examples
#' prior_lognormal(x = 10, mean = 12, cv = 0.2)
prior_lognormal<-function(x,mean=0,cv=1){
  logsd = sqrt(log(1.0+cv^2));
  logmn = log(mean)-(logsd^2)/2;
  return(RTMB::dlnorm(RTMB::AD(x),logmn,logsd,log=TRUE));
}

#' Log-density of a normal prior
#'
#' Evaluates the normal log-density parameterized by its arithmetic-scale mean
#' and coefficient of variation.
#'
#' @param x param: Numeric vector of values at which to evaluate the prior.
#' @param mean data: Arithmetic-scale mean of the distribution.
#' @param cv data: Nonnegative arithmetic-scale coefficient of variation.
#'
#' @return A numeric vector of log-density values with the same length as `x`.
#' 
#' @details The returned value should be \bold{subtracted} when minimizing an objective function. 
#' The `cv` is converted to standard deviation using `sd = abs(cv*mean)`.
#' @keywords rtmbFunction, priors
#' @export
#'
#' @examples
#' prior_normal(x = 10, mean =  12, cv = 0.2)
#' prior_normal(x =-10, mean = -12, cv = 0.2)
prior_normal<-function(x,mean=0,cv=1){
  sd = abs(cv*mean);
  return(RTMB::dnorm(RTMB::AD(x),mean,sd,log=TRUE));
}
