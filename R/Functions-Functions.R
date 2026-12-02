#' Evaluate a function by name
#'
#' Resolves and evaluates a named function using a vector of
#' sizes, parameter values, and optional constants.
#'
#' @param function_name A single character string naming a function.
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
calc_function<-function(function_name,z,parameter_values,constants=NULL){
    if (!is.character(function_name)||length(function_name)!=1L||is.na(function_name)){
      stop("'function_name' must be a single non-missing character string.");
    }
  
    fcn = match.fun(function_name);
    if (is.null(constants)) return(fcn(z,parameter_values));
    return(fcn(z,parameter_values,constants));
};

#' Evaluate a selectivity function by name
#'
#' Resolves and evaluates a supported selectivity function using a vector of
#' sizes, parameter values, and optional constants.
#'
#' @param function_name A single character string naming a supported
#'   selectivity function.
#' @param z data: Numeric vector of sizes at which to evaluate the function.
#' @param parameter_values param: Numeric vector of parameter values supplied
#'   as the second argument to the selectivity function.
#' @param constants data: Optional vector of constants supplied as the third
#'   argument to the selectivity function. The default is `NULL`.
#'
#' @return The values calculated by the named selectivity function.
#' @keywords rtmbFunction selectivity
#' @export
#'
#' @examples
#' calc_sel_function(
#'   function_name = "sel_logistic",
#'   z = seq(20, 100, by = 10),
#'   parameter_values = c(50, 8)
#' )
calc_sel_function<-function(function_name,z,parameter_values,constants=NULL){
    if (!is.character(function_name)||length(function_name)!=1L||is.na(function_name)){
      stop("'function_name' must be a single non-missing character string.");
    }
    if (!(function_name %in% .functions_sel)){
      stop(paste0("'",function_name,"' is not a valid selectivity function name."));
    }

    fcn = match.fun(function_name);
    if (is.null(constants)) return(fcn(z,parameter_values));
    return(fcn(z,parameter_values,constants));
};

#' Get an allometric function by name
#'
#' Returns a supported allometric function given its name.
#'
#' @param function_name A single character string naming a supported
#'   allometric function.
#'
#' @return The function itself.
#' @keywords rtmbFunction allometry
#' @export
#'
#' @examples
#' require(ggplot2);
#' z = seq(20, 100,by=10);
#' f = get_allometry_function("allom_w_at_z2");
#' v = f(z,c(a=0.01, b=3));
#' ggplot(data.frame(size=z,weight=v),aes(x=size,y=weight)) + geom_line() + geom_point() + geom_hline(yintercept=0,linetype=3);
#'
get_allometry_function<-function(function_name){
    if (!is.character(function_name)||length(function_name)!=1L||is.na(function_name)){
      stop("'function_name' must be a single non-missing character string.");
    }
    if (!(function_name %in% getValidFunctions_Allometry())){
      stop(paste0("'",function_name,"' is not a valid allometric function name."));
    }

    fcn = match.fun(function_name);
    return(fcn);
};

#' Evaluate an allometric function by name
#'
#' Resolves and evaluates a supported allometric function using a vector of
#' sizes, parameter values, and optional constants.
#'
#' @param function_name A single character string naming a supported
#'   allometric function.
#' @param z data: Numeric vector of sizes at which to evaluate the function.
#' @param parameter_values param: Numeric vector of parameter values supplied
#'   as the second argument to the allometric function.
#' @param constants data: Optional vector of constants supplied as the third
#'   argument to the allometric function. The default is `NULL`.
#'
#' @return The values calculated by the named allometric function.
#' @keywords rtmbFunction allometry
#' @export
#'
#' @examples
#' require(ggplot2);
#' z = seq(20, 100,by=10);
#' v = calc_allometric_function(
#'        function_name = "allom_w_at_z2",
#'        z,
#'        parameter_values = c(a=0.01, b=3)
#'      );
#' ggplot(data.frame(size=z,weight=v),aes(x=size,y=weight)) + geom_line() + geom_point() + geom_hline(yintercept=0,linetype=3);
#'
calc_allometry_function<-function(function_name,z,parameter_values,constants=NULL){
    if (!is.character(function_name)||length(function_name)!=1L||is.na(function_name)){
      stop("'function_name' must be a single non-missing character string.");
    }
    if (!(function_name %in% getValidFunctions_Allometry())){
      stop(paste0("'",function_name,"' is not a valid allometric function name."));
    }

    fcn = match.fun(function_name);
    if (is.null(constants)) return(fcn(z,parameter_values));
    return(fcn(z,parameter_values,constants));
};

#' Get a prior probability function by name
#'
#' Returns a supported prior probability function given its name.
#'
#' @param function_name A single character string naming a supported
#'   prior probability function.
#'
#' @return The function itself.
#' @keywords rtmbFunction priors
#' @export
#'
#' @examples
#' require(ggplot2);
#' vals = seq(20, 100,by=10);
#' f    = get_prior_function("prior_normal");
#' prbs = f(z,50,0.2);
#' ggplot(data.frame(value=vals,nll=prbs),aes(x=value,y=prbs)) + geom_line() + geom_point();
#'
get_prior_function<-function(function_name){
    if (!is.character(function_name)||length(function_name)!=1L||is.na(function_name)){
      stop("'function_name' must be a single non-missing character string.");
    }
    if (!(function_name %in% getValidFunctions_Priors())){
      stop(paste0("'",function_name,"' is not a valid prior probability function name."));
    }

    fcn = match.fun(function_name);
    return(fcn);
};

