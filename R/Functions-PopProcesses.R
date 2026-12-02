#--population processes
##--allometry
#' Calculate weight at size using w = a*z^b
#'
#' Calculates weight at each size using w = a*z^b.
#'
#' @param z data: Numeric vector of sizes.
#' @param params param: Numeric vector containing the scale coefficient and
#'   power coefficient, in that order.
#' @param constants Not used.
#'
#' @return A numeric vector of weights with the same length as `z`.
#' @keywords rtmbFunction
#' @export
#'
#' @examples
#' # w = a*z^b;
#' allom_w_at_z1(z = c(50, 75, 100), params = c(a=0.01, b=3))
allom_w_at_z1<-function(z,params,constants=NULL){
  w = params[1]*z^params[2];
  return(w);
}

#' Calculate weight at size using w = a*exp(b*log(z))
#'
#' Calculates weight at each size using w = a*exp(b*log(z)).
#'
#' @param z data: Numeric vector of sizes.
#' @param params param: Numeric vector containing the scale coefficient and
#'   power coefficient, in that order.
#' @param constants Not used.
#'
#' @return A numeric vector of weights with the same length as `z`.
#' @keywords rtmbFunction
#' @export
#'
#' @examples
#' # w = a*exp(b*log(z));
#' allom_w_at_z2(z = c(50, 75, 100), params = c(a=0.01, b=3))
allom_w_at_z2<-function(z,params,constants=NULL){
  w = params[1]*exp(params[2]*log(z));
  return(w);
}

#' Calculate weight at size using w = exp(a+b*log(z))
#'
#' Calculates weight at each size using w = exp(a+b*log(z)).
#'
#' @param z data: Numeric vector of sizes.
#' @param params param: Numeric vector containing the ln-scale scale coefficient and
#'   the power coefficient, in that order.
#' @param constants Not used.
#'
#' @return A numeric vector of weights with the same length as `z`.
#' @keywords rtmbFunction
#' @export
#'
#' @examples
#' # w = exp(a+b*log(z));
#' allom_w_at_z3(z = c(50, 75, 100), params = c(a=log(0.01), b=3))
allom_w_at_z3<-function(z,params,constants=NULL){
  "[<-"    <- RTMB::ADoverload("[<-");
  "c"      <- RTMB::ADoverload("c");
  "diag<-" <- RTMB::ADoverload("diag<-");
  w = exp(params[1]+params[2]*log(z));
  return(w);
}

##--recruitment
#' Calculate the recruitment size distribution using the standard GMACS approach
#' 
#' Calculates the recruitment size distribution using the standard GMACS approach
#' 
#' @param z Numeric vector of size bin cutpoints.
#' @param params Numeric vector containing the shape and *scale* parameters.
#' @param constants list with integer value element named 'maxSizeClass', or NULL.
#'
#' @return A numeric vector for the probability of size at recruitment by size bin (length is 1 less than length(z)).
#' 
#' @details The returned vector is the first difference of pgamma(z,shape=param[1],scale=param[2])
#' @keywords rtmbFunction
#' @export
#' 
#' @examples
#' zcs = seq(25,100,5);
#' zbs = zcs[1:(length(zcs)-1)]+diff(zcs)/2;
#' p_z = rec_z_gmacs(zcs,c(shape=1,scale=10),list(maxSizeClass=10))
#' require(ggplot2);
#' ggplot(data.frame(size=zbs,probability=p_z),aes(x=size,y=probability)) + geom_line() + geom_point() + geom_hline(yintercept=0,linetype=3);
#'
rec_z_gmacs<-function(z,params,constants=NULL){
  #--standard GMACS approach
  nZ = length(z)-1;
  if (!is.null(constants)) nZ = constants$maxSizeClass;
  q_z = pgamma(z,params[1],scale=params[2]);       #--calculate cumulative probability of recruiting-at-size
  p_z = diff(q_z,lag=1,differences=1);             #--calculate probability of recruitment within each size bin
  if (nZ<length(p_z)) p_z[(nZ+1):length(p_z)] = 0; #--truncate distribution to sizes lt nZ (= maxSizeClass)
  p_z = p_z/sum(p_z);                              #--normalize distribution to sum to 1
  return(p_z);
}

#' Calculate the recruitment size distribution using an old TCSAM02 approach
#' 
#' Calculates the recruitment size distribution using an old TCSAM02 approach
#' 
#' @param z Numeric vector of size bin cutpoints.
#' @param params Numeric vector containing the shape and *scale* parameters.
#' @param constants list with integer value element named 'maxSizeClass', or NULL.
#'
#' @return A numeric vector for the probability of size at recruitment by size bin (length is 1 less than length(z)).
#' 
#' @details The returned vector is the first difference of pgamma(z,shape=param[1],scale=param[2])
#' @keywords rtmbFunction
#' @export
#' 
#' @examples
#' zcs = seq(25,100,5);
#' zbs = zcs[1:(length(zcs)-1)]+diff(zcs)/2;
#' p_z = rec_z_tcsam02(zbs,c(shape=1,scale=10),list(maxSizeClass=10))
#' require(ggplot2);
#' ggplot(data.frame(size=zbs,probability=p_z),aes(x=size,y=probability)) + geom_line() + geom_point() + geom_hline(yintercept=0,linetype=3);
#'
rec_z_tcsam02<-function(z,params,constants=NULL){
  nZ = length(z)-1;
  if (!is.null(constants)) nZ = constants$maxSizeClass;
  dzs = z+(z[2]-z[1])/2.0-z[1]; #--size increment above minimum size in model
  aR  = params[1]/params[2];    #--gamma distribution "shape" parameter
  bR  = params[2];              #--gamma distribution "scale" parameter
  p_z = dzs^((aR/bR)-1.0)*exp(-dzs/bR); #--unscaled gamma function value
  nZ  = constants$maxSizeClass;           #--max size class (integer)
  sm  = sum(p_z[(nZ+1):length(p_z)]);     #--sum over size classes > nZ
  p_z[(nZ+1):length(p_z)] = 0;            #--zero-out values in size classes > nZ
  p_z[nZ] = sm + p_z[nZ];                 #--aggregate into size class nZ
  p_z = p_z/sum(p_z);           #--Standardize to sum to 1.0
  return(p_z);
}
