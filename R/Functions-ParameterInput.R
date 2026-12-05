#' Get compact readr column-type codes
#'
#' Determines the pillar type of each column in a data frame and converts the
#' types to the compact codes accepted by the `col_types` argument to
#' [readr::read_csv()].
#'
#' @param df A data frame or tibble.
#'
#' @return A single character string containing one readr column-type code for
#'   each column of `df`, in column order.
#'
#' @examples
#' test <- tibble::tibble(a = 10, b = "a", valid = TRUE)
#' get_col_types_from_dataframe(test)
get_col_types_from_dataframe <- function(df) {
    types <-structure(list(code = c("c", "i", "d", "l", "f", "D", "T", "t"), 
                           col_type = c("chr", "int", "dbl", "lgl", "fct", "date", "dttm", "time")),
                     class = c("tbl_df", "tbl", "data.frame"), 
                     row.names = c(NA, -8L));
    col_types = df |> 
                  dplyr::summarise(across(dplyr::everything(), pillar::type_sum)) |> 
                  tidyr::pivot_longer(dplyr::everything(), names_to = "col_names", values_to = "col_type") |> 
                  dplyr::left_join(types) |> 
                  dplyr::pull(code) |> 
                  stringr::str_c(collapse = "");
    return(col_types)
}

#'
#' @title Create an input section template for the values of coefficients defining the fixed effects part of a parameter
#' @description Function to create an input section template for the values of coefficients defining the fixed effects part of a parameter.
#' @param dfrMM - model matrix dataframe for parameter
#' @param transform - scale(s) on which coefficients are defined ("none" or "log", "logit","logistic")  
#' @param initial - initial value(s) on transform scale (default = 0)
#' @param lower - lower bound(s) of transform scale (default=-Inf)
#' @param upper - upper bound(s) on transform scale (default = +Inf)
#' @param phase - flag(s) indicating whether coefficients should be estimated
#' @param pdf - name(s) of prior probability function (default = "none")
#' @param p1 - expected value(s) for prior (default = 0)
#' @param p2 - dispersion(s) for prior (default = +Inf)
#' @return a dataframe resulting from binding the columns of dfrMM to those of a 
#' dataframe created by adding an id column ("pid) and a "mirror" column to the 
#' remainder of the inputs organized as a dataframe. 
#' @details The inputs other than `dfrMM` are used to create a secondary dataframe to 
#' be bound to `dfrMM` using [dplyr::bind_cols], adding a "pid" column that assigns an 
#' integer id to each coefficient and a "mirror" column that the user can use to link a 
#' coefficient value to another.
#' @examplesIf FALSE
#' # example code
#' ##--define model dimensions
#' fleets  = c("TCF","SCF","RKF");#--fleets
#' years   = 2020:2025;
#' seasons = 1:2;
#' sexes = c("male","female");
#' sizes = seq(27.5,182.5,5);
#' ##--create model matrix dataframe for fixed effects portion of parameter
#' dfrMM = tidyr::expand_grid(f=fleets[c(1,3)],
#'                            x=sexes);
#' dfrFPIT = createParameterInputTemplate_Fixed();
#' cat(writeToStr_Dataframe(dfrFPIT));
#' dfrFPIT = createParameterInputTemplate_Fixed(dfrMM);
#' cat(writeToStr_Dataframe(dfrFPIT));
#'
#' @importFrom dplyr bind_cols 
#' @importFrom tibble tibble
#' @export
createParameterInputTemplate_Fixed<-function(dfrMM=NULL,
                                             transform="none",
                                             initial=0,
                                             lower=-Inf,
                                             upper=Inf,
                                             phase=1,
                                             pdf="none",
                                             p1=0,
                                             p2=Inf){
  if (is.null(dfrMM)){
    pid = as.integer(0);
  } else {
    nr = nrow(dfrMM);
    pid = as.integer(1:nr);
  }
  e_cols=c("pid","mirror","tform","initial","lower","upper","phase","pdf","p1","p2");
  dfrE = tibble::tibble(pid=pid,mirror=as.integer(0),tform=transform,
                        initial=initial,lower=lower,upper=upper,phase=as.integer(phase),pdf=pdf,p1=p1,p2=p2);
  dfrI = dplyr::bind_cols(dfrMM,dfrE);
  return(dfrI);
}

#'
#' @title Create an input section template for the values of coefficients defining the environmental covariates part of a parameter
#' @description Function to create an input section template for the values of coefficients defining the environmental covariates part of a parameter.
#' @param dfrMM - model matrix dataframe for the environmental covariates part of a parameter
#' @param transform - scale(s) on which coefficients are defined ("none" or "log", "logit","logistic")  
#' @param initial - initial value(s) on transform scale (default = 0)
#' @param lower - lower bound(s) on transform scale (default=-Inf)
#' @param upper - upper bound(s) on transform scale (default = +Inf)
#' @param phase - flag(s) indicating whether coefficients should be estimated
#' @param pdf - name(s) of prior probability function (default = "none")
#' @param p1 - expected value(s) for prior (default = 0)
#' @param p2 - dispersion(s) for prior (default = +Inf)
#' @return a dataframe resulting from binding the columns of dfrMM to those of a 
#' dataframe created by adding an id column ("pid) and a "mirror" column to the 
#' remainder of the inputs organized as a dataframe. 
#' @details The inputs other than `dfrMM` are used to create a secondary dataframe to 
#' be bound to `dfrMM` using [dplyr::bind_cols], adding a "pid" column that assigns an 
#' integer id to each coefficient and a "mirror" column that the user can use to link a 
#' coefficient value to another.
#' 
#' `dfrMM` should include columns "eid", "y_lag", and "s_lag" indicating
#'   * eid: index of corresponding environmental covariate (integer \gt 0)
#'   * y_lag: year lag to apply to environmental covariate (integer \ge 0)
#'   * s_lag: season lag to apply to environmental covariate (integer \ge 0)
#'   
#' @examplesIf FALSE
#' # example code
#' ##--define model dimensions
#' fleets  = c("TCF","SCF","RKF");#--fleets
#' sexes = c("male","female");    #--sexes
#' eid = c(1,2);                  #--environmental index id's
#' ##--create model matrix dataframe for fixed effects portion of parameter
#' dfrMM = dplyr::bind_rows(
#'           tidyr::expand_grid(f=fleets[1],
#'                              x=sexes,
#'                              eid=eid[1],
#'                              y_lag=1,
#'                              s_lag=0),
#'           tidyr::expand_grid(f=fleets[2],
#'                              x=sexes,
#'                              eid=eid,
#'                              y_lag=c(0,1),
#'                              s_lag=c(1,0));
#' dfrECIT = createParameterInputTemplate_EnvCovs(dfrMM);
#' cat(writeToStr_Dataframe(dfrECIT));
#'
#' @importFrom dplyr bind_cols 
#' @importFrom tibble tibble
#' @export
createParameterInputTemplate_EnvCovs<-function(dfrMM=NULL,
                                               transform="none",
                                               initial=0,
                                               lower=-Inf,
                                               upper=Inf,
                                               phase=1,
                                               pdf="none",
                                               p1=0,
                                               p2=Inf){
  if (is.null(dfrMM)){
    pid = as.integer(0);
  } else {
    nr = nrow(dfrMM);
    pid = as.integer(1:nr);
  }
  e_cols=c("pid","mirror","tform","initial","lower","upper","phase","pdf","p1","p2");
  dfrE = tibble::tibble(pid=pid,mirror=as.integer(0),tform=transform,
                        initial=initial,lower=lower,upper=upper,phase=as.integer(phase),pdf=pdf,p1=p1,p2=p2);
  dfrP = tibble::tibble(type=c("eps","rho"));
  dfrI = dplyr::bind_cols(dfrMM,dfrP,dfrE);
  return(dfrI);
}

#' Expand model frames in parameter specification table
#'
#' Builds a model frame for each row of a parameter specification table by
#' combining its time frames, fleets, and population dimensions.
#'
#' @param tblPars A data frame containing parameter specifications. It must
#'   include the columns `pid`, `MFs`, `models`, `contrasts`, and `label`.
#' @param lstMFs A named list of model frames (tibbles) referenced by model frame names in the
#'   `MFs` column of `tblPars`.
#'
#' @return A tibble with one row per parameter specification and a list-column
#'   named `mf` containing the expanded model frames.
#' 
#' @details The columns in `tblPars` must include (others are ignored):
#' 
#'   * `pid` - an unique integer identifying the parameter definition
#'   * `MFs` - a string identifying the model frames to include (see below)
#'   * `models` - a formula describing fixed, smooth, and random effects
#'   * `contrasts` - a string identifying fixed effects contrasts (or NA)
#'   * `label` - a label to use to identify the parameter definition
#' 
#' `MFs` is a string identifying the combination of model frames to use to expand the effects formulas. A single 
#' model frame can be specified simply by its name. Multiple model frames must be specified using the format 
#' [..mf1;..mf2;...], where mf1 and mf2 are names of model frames. The "."'s are optional spacers 
#' (and ignored when parsing this element), individual model frames are separated by semicolons (";"). 
#' 
#' To specify `contrasts`, use a square bracked string of the form "[x=contrast1;y=contrast2;...]" where 
#' contrast1, etc. are each one of "contr.helmert", "contr.poly", "contr.sum", or "contr.treatment". 
#' Extra "."'s as spacers are not allowed in this string, in contrast to those for `MFs`.
#' 
#' @export
#'
expandParamsMFs<-function(tblPars,lstMFs){
  evalTxt<-function(txt,lstMFs){
    if (is.na(txt)||stringr::str_equal(txt,"NA")) return(NULL);

    if (stringr::str_starts(txt,"tbl")){
      tbl = lstMFs[[txt]];
    } else if (stringr::str_detect(txt,"=")){
      tbl = eval(parse(text=paste0("tibble::tibble(",txt,")")));
    } else {
      #--the following should only occur if `txt` came from the "fleets" column
      tbl = tibble::tibble(f=txt);
    }
    return(tbl);
  }
  lstAll = list();
  for (r in 1:nrow(tblPars)){
    #--testing: r = 1;
    rw = tblPars[r,];
    strMFs = parseBlock(rw$MF);
    tblMF = NULL;
    for (strMF in strMFs){
      tblMF = tidyr::expand_grid(tblMF,evalTxt(strMF,lstMFs));
    }
    lstCTs = NULL;
     if (!is.na(rw$contrasts)){
      strCTs = parseBlock(rw$contrasts,remove="");
     for (strCT in strCTs){
        pstr = strCT |> stringr::str_split_1("=");
        lstCTs[[pstr[1]]] = pstr[2];
      }
    }
    # tblYS   = evalTxt(rw$timeFrames,lstMFs);
    # tblFlts = evalTxt(rw$fleets,lstMFs);
    # tblPDs  = evalTxt(rw$popDims,lstMFs);
    # tblMF   = tidyr::expand_grid(tblYS,tblFlts,tblPDs);
    lstAll[[r]] = tibble::tibble(pid=rw$pid,
                                 param=rw$param,
                                 mf=list(mf=tblMF),
                                 model=rw$model,
                                 contrasts=lstCTs,
                                 label=rw$label);
  }
  tblAll = dplyr::bind_rows(lstAll);
  return(tblAll);
}

#' Expand parameter model frames and model matrices
#'
#' For each parameter specification, separates its model formula into fixed,
#' smooth, and random-effects components and constructs the corresponding model
#' frames and model matrices. Columns associated with unused factor levels are
#' removed from each model matrix.
#'
#' @param tblParams A data frame or tibble containing one row per parameter
#'   specification.
#' @param tblMFs A data frame or tibble with one row per parameter
#'   specification. It must contain `model`, a character representation of the
#'   model formula; `mf`, a list-column of model-frame data; and `contrasts`, an
#'   optional contrasts specification.
#'
#' @return A tibble formed by column-binding `tblParams` to three list-columns:
#'   `lstFEs`, `lstSMs`, and `lstREs`. Each list-column contains the formulas,
#'   model frames, model matrices, and distinct combinations constructed for
#'   the corresponding effects type.
#' @export
#'
#' @examplesIf FALSE
#' expandParamsForMFs(tblParams, tblMFs)
expandParamsForMFs<-function(tblParams,tblMFs){
  lstExpMFs = list();
  for (r in 1:nrow(tblMFs)){
    #--testing r = 1;
    cat("expanding row",r,"\n");
    rw = tblMFs[r,];
    mdl = as.formula(rw$model[1]);
    ##--fixed effects
    lstFEs = list();
    if (hasFEs(mdl)){
      fFEs = getFEs(mdl);
      mfFEs = dplyr::distinct(model.frame(fFEs,rw$mf[1][[1]]));  #--model frame
      if (is.null(rw$contrasts)){
        mmFEs = gmacs.model.matrix(fFEs,mfFEs); #--model matrix, but may be "expanded" for missing factors levels
      } else {
        mmFEs = stats::model.matrix(fFEs,mfFEs,contrasts.arg=rw$contrasts);
      }
      #--drop columns involving missing factor levels
      idxs = which(colSums(abs(mmFEs))>0);
      if (length(idxs)>0) mmFEs = mmFEs[,idxs,drop=FALSE];
      #--combine model frame and model matrix
      mfmmFEs = dplyr::bind_cols(mfFEs,mmFEs);
      #--identify distinct combinations
      umfmmFEs = dplyr::distinct(mfmmFEs);
      #--create table
      lstFEs = list(fFEs=fFEs,mfFEs=mfFEs,mmFEs=mmFEs,umfmmFEs=umfmmFEs,
                    mfmmFEs=rw$mf[1][[1]] |> dplyr::inner_join(mfmmFEs));
      rm(fFEs,mfFEs,mfmmFEs,umfmmFEs);
    }
    ##--smooths
    lstSMs = list();
    if (hasSMs(mdl)){
      fSMs = getSMs(mdl);
      mfSMs = model.frame(fSMs,rw$mf[1][[1]]);  #--model frame
      mmSMs = gmacs.model.matrix(fSMs,rw$mf[1][[1]]); #--model matrix, but may be "expanded" for missing factors levels
      #--drop missing factor levels
      idxs = which(colSums(abs(mmSMs))>0);
      if (length(idxs)>0) mmSMs = mmSMs[,idxs];
      #--combine model frame and model matrix
      mfmmSMs = dplyr::bind_cols(mfSMs,mmSMs);
      #--identify distinct combinations
      umfmmSMs = dplyr::distinct(mfmmSMs);
      #--create table
      lstSMs = list(fSMs=fSMs,mfSMs=mfSMs,mmSMs=mmSMs,umfmmSMs=umfmmSMs,
                    mfmmSMs=rw$mf[1][[1]] |> dplyr::inner_join(mfmmSMs));
      rm(fSMs,mfSMs,mfmmSMs,umfmmSMs);
    }
    ##--random effects
    lstREs = list();
    if (hasREs(mdl)){
      fREs = getREs(mdl);  #--returns ~ 0 + RE_terms, with valid covariance info removed to leave "bare" terms
      mfREs = dplyr::distinct(model.frame(reformulas::subbars(fREs),rw$mf[1][[1]]));    #--create the model frame
      mmREs = gmacs.model.matrix(reformulas::subbars(fREs),mfREs);                      #--model matrix, but may be "expanded" for missing factors levels
      if (colnames(mmREs)[1]=="(Intercept)") mmREs=mmREs[,colnames(mmREs)[2:dim(mmREs)[2]]]; # remove intercept
      #--drop missing factor levels
      idxs = which(colSums(abs(mmREs))>0);
      if (length(idxs)>0) mmREs = mmREs[,idxs];
      #--combine model frame and model matrix
      mfmmREs = dplyr::bind_cols(mfREs,mmREs);
      #--identify distinct combinations
      umfmmREs = dplyr::distinct(mfmmREs);
      #--create table
      lstREs = list(fREs=fREs,mfREs=mfREs,mmREs=mmREs,umfmmREs=umfmmREs,
                    mfmmREs=rw$mf[1][[1]] |> dplyr::inner_join(mfmmREs));
      rm(idxs,fREs,mfREs,mfmmREs,umfmmREs);
    }
    lstExpMFs[[r]] = tibble::tibble(lstFEs=list(lstFEs=lstFEs),lstSMs=list(lstSMs=lstSMs),lstREs=list(lstREs=lstREs));
    rm(lstFEs,lstSMs,lstREs);
  }
  ##--create tibble with expanded model frames for each parameter
  tblExpMFs = dplyr::bind_rows(lstExpMFs);
  ##--create tibble with expansion info for each parameter by appending `tblExpMFs` columnwise to `tblPars`
  tblExpParams = dplyr::bind_cols(tblParams,tblExpMFs);
  return(tblExpParams)
}

#' Insert variable names into an ordered vector
#'
#' Adds names not already present in an existing named character vector while
#' preserving the relative order specified by `newV`.
#'
#' @param newV A character vector of variable names in the desired relative
#'   order.
#' @param oldV A named character vector whose names are identical to its
#'   values, or `NULL`.
#'
#' @return A named character vector containing the values from `oldV` and any
#'   missing values from `newV`. Each element is named with its value.
#' @export
#'
#' @examples
#' oldV <- c(year = "year", sex = "sex");
#' newV <- c("year", "fleet", "sex");
#' insertVarNames(newV, oldV);
insertVarNames <- function(newV, oldV = NULL) {
  missingV <- newV[!newV %in% unname(oldV)];
  if (length(missingV) == 0) {
    return(oldV);
  }
  result <- oldV;
  for (value in missingV) {
    newPosition <- match(value, newV);
    followingV <- newV[seq_along(newV) > newPosition];
    followingPosition <- match(followingV, unname(result), nomatch = 0L);
    followingPosition <- followingPosition[followingPosition > 0L];
    value <- stats::setNames(value, value);
    if (length(followingPosition) == 0) {
      result <- c(result, value);
    } else {
      insertAfter <- min(followingPosition) - 1L;
      result <- append(result, value, after = insertAfter);
    }
  }
  return(result);
}

#' Create a fixed-effect parameters table
#'
#' Creates and combines fixed-effect parameter rows for all rows of an expanded
#' parameters specification table.
#'
#' @param tblExpPars An expanded selectivity parameter specification table.
#'   Each row must contain the inputs required by
#'   [tblParValues_FixedEffects()].
#'
#' @return A tibble containing parameter identifiers, model-frame variables,
#'   initial values, bounds, estimation phases, priors, and labels.
#' @export
createParsValsInfo_FixedEffects<-function(tblExpPars){
  lst  = list();
  vars = NULL;
  for (r in 1:nrow(tblExpPars)){
    #--testing: r = 1;
    rw = tblExpPars[r,];
    res = createParValues_FixedEffects(rw); #--list(tbl,vars)
    vars = insertVarNames(res$vars,vars);
    lst[[r]] = res$tbl;
  }
  tbl = dplyr::bind_rows(lst);
  tbl = tbl[,c("pid","pidx","param",vars,"init","lb","ub","phs","prior","p1","p2","label")];
  return(tbl);
}

#' Create fixed-effect parameter rows
#'
#' Creates fixed-effect parameter rows for one expanded parameter
#' specification.
#'
#' @param rw A one-row data frame containing `pid`, `param`, `label`, and
#'   `lstFEs`. The `lstFEs` column must contain fixed-effect model-frame
#'   information, including `mfFEs` and `umfmmFEs`.
#'
#' @return A list with `tbl`, a tibble of fixed-effect parameter rows, and
#'   `vars`, a character vector naming the model-frame variables.
#' @export
createParValues_FixedEffects<-function(rw){
  lstFEs  = rw$lstFEs$lstFEs;
  nvar    = ncol(lstFEs$mfFEs);
  tblVars = lstFEs$umfmmFEs[,1:nvar,drop=FALSE];
  strVars = names(tblVars);
  vecVars = apply(tblVars, 1, paste, collapse = "_");
  tblVars = tblVars |> dplyr::mutate(pid=rw$pid,pidx=dplyr::row_number(),param=rw$param,.before=1);
  lstVals = list();
  for (r in 1:nrow(lstFEs$umfmmFEs)){
    lstVals[[r]] = 
             tibble::tibble(init=0.0,
                            lb=-Inf,
                            ub=Inf,
                            phs=1,
                            prior="none",
                            p1=NA_real_,
                            p2=NA_real_,
                            label=paste0(rw$label,"_",vecVars[r]));
  }
  tblVals = dplyr::bind_rows(lstVals);
  tbl = dplyr::bind_cols(tblVars,tblVals)
  return(list(tbl=tbl,vars=strVars));
}

