#' Create model dimensions
#'
#' Creates all combinations of the supplied dimension values. Missing model
#' dimensions are added with the value `"undetermined"`, and columns that are
#' not recognized model dimensions are removed.
#'
#' @param ... Named vectors of dimension values passed to
#'   [tidyr::expand_grid()]. Names should be model dimensions returned by
#'   [getDimNames()].
#'
#' @return A tibble containing the model dimensions returned by [getDimNames()]
#'   in standard order.
#' @export
#'
#' @examples
#' create_model_dimensions(y = 2020:2021, x = c("male", "female"))
create_model_dimensions<-function(...){
  tmp = tidyr::expand_grid(...);
  dimensions = getDimNames();
  missing_dimensions = setdiff(dimensions,names(tmp));
  for (dimension in missing_dimensions){
    tmp[[dimension]] = "undetermined";
  }
  tmp = dplyr::select(tmp,dplyr::all_of(dimensions));
  return(tmp);
}

#' @title Get standard population dimensions as a tibble 
#' @description Function to get standard population dimensions as a tibble. 
#' @returns A [tibble::tibble] with columns "variable" and "description" 
#' describing the standard population dimensions
#' @details The tibble lists "standard" dimensions that define a population at a 
#' single time. None of these other than "z" (size) is required.
#' @export
getTbl_PopDimsStd<-function(){
  tbl = tibble::tribble(~dimension,~description,
                        "x","sex",
                        "m","maturity state",
                        "c","shell condition",
                        "z","size"
                       );
  return(tbl);
}

#' @title Get "extra" population dimensions as a tibble 
#' @description Function to get "extra" population dimensions as a tibble. 
#' @returns A [tibble::tibble] with columns "variable" and "description" 
#' describing the standard population dimensions
#' @details The tibble lists "extra" dimensions that may define a population at a 
#' single time. 
#' @export
getTbl_PopDimsXtra<-function(){
  tbl = tibble::tribble(~dimension,~description,
                        "r","region or area",
                        "a","cohort age",
                        "p","post-molt age"
                       );
  return(tbl);
}
#' @title Get standard population dimensions as a tibble 
#' @description Function to get standard population dimensions as a tibble. 
#' @returns A [tibble::tibble] with columns "variable" and "description" 
#' describing the standard population dimensions
#' @details The tibble lists "standard" dimensions that define a population at a 
#' single time. None of these other than "z" (size) is required.
#' @export
getTbl_StdModDims<-function(){
  tbl = tibble::tribble(~dimension,~description,
                        "y","year",
                        "s","season",
                        "f","fleet"
                       );
  tbl = dplyr::bind_rows(tbl,getTbl_StdPopDims);
  return(tbl);
}

#' @title Get model dimension names
#' @description Function to get model dimension names.
#' @return character vector with model dimension names
#' @export
getDimNames<-function(){
  return(c("y","s","f","r","a","p","x","m","c","z"));
}

#' @title Get which model dimensions are identified in a character vector
#' @description Function to get which model dimensions are identified in a character vector.
#' @param char_vec - character vector to check for model dimension names
#' @return character vector with identifed model dimension names
#' @export
whichDims<-function(char_vec){
  return(char_vec[char_vec %in% getDimNames()]);
}

