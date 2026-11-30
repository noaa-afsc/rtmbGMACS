
#' @title Convert values to the logistic scale
#' @description Function to convert values to the logistic scale.
#' @param x - numeric object
#' @return 1.0/(1.0+exp(-x)), with same names and class as `x`
#' @details inverse of logit function.
#' @export
#'
logistic<-function(x){
  y = 1.0/(1.0+exp(-x));
  names(y) = names(x);
  return(y);
}

#'
#' @title Convert values to the logit scale
#' @description Function to convert values to the logit scale.
#' @param x - numeric object
#' @return log(x/(1-x)), with same names and class as `x`
#' @details inverse of logistic function. Values of `x` outside the
#' (0,1) range generate NaNs.
#' @export
#'
logit<-function(x){
  y = log(x/(1-x));
  names(y) = names(x);
  return(y);
}

#' @title Calculate a 0-symmetric logit function
#' @description Function to calculate a logit function centered on 0
#' @param x - numeric vector with values from -1.0 to 1.0 at which to calculate the symmetric logit function
#' @return a numeric vector with the same size and names (if any) as `x`
#' @details This is the inverse to `symlogistic` (see examples)
#' @examplesIf FALSE
#' ##--R context
#' x = seq(-0.99,0.99,0.01);
#' y = symlogit(x);
#' head(y);
#' xp = symlogistic(y) - x
#' ##--RTMB context
#' x = RTMB::AD(seq(-0.49,0.49,0.01),force=TRUE);
#' y = symlogit(x);
#' head(y)
#' @export
#'
symlogit<-function(x){
  y = (x+1)/2.0;
  y = log(y/(1-y));
  names(y) = names(x);
  return(y)
};

#' @title Calculate a 0-symmetric logistic function between -1 and 1
#' @description Function to calculate a logistic function centered on 0
#' @param x - numeric vector at which to calculate the symmetric logistic function
#' @return a numeric vector with the same size and names (if any) as `x`
#' @details This is the inverse to `symlogit` (see examples)
#' @examplesIf FALSE
#' ##--R context
#' x = seq(-5,5,0.1);
#' y = symlogistic(x);
#' head(y);
#' xp = symlogit(y) - x
#' ##--RTMB context
#' x = RTMB::AD(seq(-5,5,0.1),force=TRUE);
#' y = symlogistic(x);
#' head(y)
#' @export
#'
symlogistic<-function(x){
  y = 2.0*exp(x)/(1+exp(x))-1.0;
  names(y) = names(x);
  return(y);
}

#' Calculate bin centers
#'
#' Calculates the midpoint of each pair of adjacent bin boundaries.
#'
#' @param x Numeric vector of bin boundaries.
#'
#' @return A numeric vector of length `length(x) - 1` containing the bin
#'   centers.
#' @export
#'
#' @examples
#' calcBinCenters(c(0, 10, 20, 40))
calcBinCenters<-function(x){
  n = length(x) - 1;
  y = x[1:n] + 0.5*diff(x);
  return(y);
}

#' Evaluate a function by name
#'
#' Resolves and evaluates a supported function using a vector of
#' sizes, parameter values, and optional constants.
#'
#' @param function_name A single character string naming a supported
#'   function.
#' @param z data: Numeric vector of sizes at which to evaluate the function.
#' @param parameter_values param: Numeric vector of parameter values supplied
#'   as the second argument to the function.
#' @param constants data: Optional vector of constants supplied as the third
#'   argument to the function. The default is `NULL`.
#'
#' @return The values calculated by the named function.
#' @keywords rtmbFunction 
#' @export
#'
#' @examples
#' calc_function(
#'   function_name = "sel_logistic",
#'   z = seq(20, 100, by = 10),
#'   parameter_values = c(50, 8)
#' )
calc_function = function(function_name,z,parameter_values,constants=NULL){
    if (!is.character(function_name)||length(function_name)!=1L||is.na(function_name)){
      stop("'function_name' must be a single non-missing character string.");
    }
    # if (!(function_name %in% .functions_sel)){
    #   stop(paste0("'",function_name,"' is not a valid selectivity function name."));
    # }

    fcn = match.fun(function_name);
    if (is.null(constants)) return(fcn(z,parameter_values));
    return(fcn(z,parameter_values,constants));
};
