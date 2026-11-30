#--example: allometry specification by array
if (!exists("dirPrj")){
  dirPrj = ".";
  if (rstudioapi::isAvailable())
    dirPrj = file.path(rstudioapi::getActiveProject(),"notes_for_code");
  cat(paste0("Using base folder '",dirPrj,"'\n"));
}

##--specify model dimensions
example_file = file.path(dirPrj,"example_ModelDimensions-02.R");
if (!file.exists(example_file)) {
  stop(paste0("file path is incorrect: ",example_file));
} else {
  source(example_file,local=knitr::knit_global());
}

##--weight-at-size parameterization

##--create necessary model frames to describe parameterization
lstMFs = list(); #--list of "model frames"
lstMFs$tblPDs_M  = dimsPD |> dplyr::filter(x=="M") |> dplyr::select(x)   |> dplyr::distinct();
lstMFs$tblPDs_FM = dimsPD |> dplyr::filter(x=="F") |> dplyr::select(x,m) |> dplyr::distinct();
###--create table linking model frames with fixed effects, environmental covariates, and random effects for selectivity/retention parameters
str = paste0("
 pid   param    MF           model   contrasts    label
  1    a       [tblPDs_M]    ~0+x      NA         males_a
  2    b       [tblPDs_M]    ~0+x      NA         males_b
  3    a       [tblPDs_FM]   ~0+x:m    NA         females_a
  4    b       [tblPDs_FM]   ~0+x:m    NA         females_b
")
tblAllomPars = readr::read_csv(str |> whitespace_groups_to_commas(),progress=FALSE,show_col_types=FALSE);
cap = "tblAllomPars, a tibble describing sex/maturity-specific parameters."
kableExtra::kbl(tblAllomPars,booktabs=TRUE,longtable=TRUE,caption=cap);
rm(cap,str);


###--expand the parameters by the model frames
tblMFs = expandParamsMFs(tblAllomPars,lstMFs);
tblExpAllomPars = expandParamsForMFs(tblAllomPars,tblMFs);
for (r in 1:nrow(tblExpAllomPars)){
  cap = paste0("Unique model matrix rows")
}
#--NOTE: can't just kableExtra::kbl(tblExpAllomPars) to see correct structure
#rm(cap,r,lstExpMFs,tblExpMFs,tblAllomPars);


tblAllomParsValsInfo_FEs = createParsValsInfo_FixedEffects(tblExpAllomPars) |> 
                           dplyr::mutate(pvid=dplyr::row_number(),.before=1);
cap = "Table defining allometry parameter initial values, bounds, estimation phase, and prior probability characteristics."
str = paste0(
"  pid  pidx  x   init     label
     1     1   M  0.00027  males_a
     2     1   M  3.022134 males_b 
"
);
tblAllomParInits1 = readr::read_csv(str |> whitespace_groups_to_commas(),
                                progress=FALSE,show_col_types=FALSE,
                                col_types="iicdc");
str = paste0(
" pid  pidx  x   m   init       label
   3     1  F  imm  0.000562    females_a(immature)
   4     1  F  imm  2.816928    females_b(immature)
   3     2  F  mat  0.000441    females_a(mature)
   4     2  F  mat  2.898686    females_b(mature)
");
tblAllomParInits2 = readr::read_csv(str |> whitespace_groups_to_commas(),
                                    progress=FALSE,show_col_types=FALSE,
                                    col_types="iiccdc");
tblAllomParInits = dplyr::bind_rows(tblAllomParInits1,tblAllomParInits2) |> 
                   dplyr::relocate(init,.after=dplyr::last_col()) |> 
                   dplyr::arrange(pid,pidx);
tblAllomParsValsInfo_FEs$init = tblAllomParInits$init;
kableExtra::kbl(tblAllomParsValsInfo_FEs,booktabs=TRUE,longtable=TRUE,caption=cap);


## Allometric functions

### Allometric functions are implicitly functions of crab size, *z*, 
### and explicitly functions of parameters through `pids`.

##--allometric function definitions
str = paste0("
fid  function       pids        label
1   allom_w_at_z    [1;2]       male_allometry
2   allom_w_at_z    [3;4]       female_allometry
")
tblAllomFcns = readr::read_csv(str |> whitespace_groups_to_commas(),progress=FALSE,show_col_types=FALSE)
cap = paste0("tblAllomFcns, a `tibble` describing the types of allometric functions used in the model. ");
kableExtra::kbl(tblAllomFcns,booktabs=TRUE,longtable=TRUE,caption=cap);

### Evaluation 

#### Extract parameter values for each function evaluation
drop_cols = c("pidx","label")[c("pidx","label") %in% names(tblAllomParInits)];
tblAPIs = tblAllomParInits |> dplyr::select(!tidyr::all_of(drop_cols));
lstAllomFcnsVals = list();
for (fid_ in 1:nrow(tblAllomFcns)){
  #--testing: fid_ = 1;
  rw = tblAllomFcns[fid_,];
  fid = rw$fid;
  pids = parseBlocks(rw$pids);
  npid = length(pids);

  tblPars = tblAPIs |> dplyr::filter(pid %in% pids) |> 
              dplyr::mutate(pid=factor(paste0("param",pid),levels=paste0("param",pids))) |>
              dplyr::arrange(pid) |>
              tidyr::pivot_wider(names_from="pid",values_from="init",names_sort=FALSE) |>
              remove_aLL_NA_columns(); 
  if (nrow(tblPars |> tidyr::drop_na())==0){
    #--parameters don't share same model frame variables
    tblPars = combine_disjoint_parameter_values(tblPars,npid);
  }
  tblPars = tblPars |> tidyr::drop_na();
  nc = ncol(tblPars);
  tblPars = tblPars |> dplyr::rowwise() |> dplyr::mutate(par_vals=list(vals=dplyr::c_across((nc-npid+1):nc))) |>
              dplyr::select(!tidyselect::starts_with("param"));
  tblAllomFcnVals = dplyr::bind_cols(rw,tblPars);
  lstAllomFcnsVals[[paste0(fid)]] = tblAllomFcnVals;
  rm(fid_,rw,fid,pids,npid,tblPars,nc,tblAllomFcnVals);
} #--loop over fid


#### Evaluate the allometric functions.

  lst = list();
  for (i in 1:length(lstAllomFcnsVals)){
    #--testing: i = 1;
    tbl = lstAllomFcnsVals[[i]];
    lst1 = list();
    for (r in 1:nrow(tbl)){
      #--testing r = 1;
      rw = tbl[r,];
      nf = ncol(rw)-5;
      fcs = names(rw)[4+1:nf];
      tblFCs = (rw[,fcs] |> dplyr::inner_join(dimsPD))[,c(fcs,"z")] |> 
                 dplyr::distinct();
      rw$z = list(z=tblFCs$z);
      rw$vals = list(vals=calc_function(rw$`function`,rw$z[[1]],rw$par_vals[[1]]));
      lst1[[r]] = rw;
    }
    lst[[i]] = dplyr::bind_rows(lst1);
  }
  lstAllomFcnsVals = lst;
  rm(lst);

### plot results
require(ggplot2);
for (i in 1:length(lstAllomFcnsVals)){
  #--testing: i = 1;
  tbl = lstAllomFcnsVals[[i]];
  lst = list();
  for (r in 1:nrow(tbl)){
    #-testing: r = 1;
    rw = tbl[r,];
    nf = ncol(rw)-7;
    fcs = names(rw)[4+1:nf];
    lbl = paste(fcs[1],rw[1,fcs[1]],sep=": "); ctr = 2;
    while(ctr<=length(fcs)){
      lbl=paste(lbl,paste(fcs[ctr],rw[1,fcs[ctr]],sep=": "),sep="; ");
      ctr=ctr+1;
    }
    lst[[r]] = tibble::tibble(z=rw$z[[1]],y=rw$vals[[1]],lbl=lbl);
  }
  tbl2 = dplyr::bind_rows(lst);
  p = ggplot(tbl2,aes(x=z,y=y,colour=lbl)) + geom_line() + geom_point() + 
        geom_hline(yintercept=0,linetype=3) + 
        scale_y_continuous() + 
        labs(x="size",y="weight-at-size",colour="category") + 
        wtsPlots::getStdTheme() + wtsPlots::setLegendPosition_UpperLeft();
  cap = tbl$label[1];
  wtsQMD::printGGplot(p,cap=cap);
}

## export to text
lstAll = list();
fcsAll = character(0);
for (i in 1:length(lstAllomFcnsVals)){
  #--testing: i = 1;
  tbl = lstAllomFcnsVals[[i]];
  lst = list();
  for (r in 1:nrow(tbl)){
    #-testing: r = 1;
    rw = tbl[r,];
    nf = ncol(rw)-7;
    fcs = names(rw)[4+1:nf];
    fcsAll = c(fcsAll,fcs);
    lbl = paste(fcs[1],rw[1,fcs[1]],sep=":"); ctr = 2;
    while(ctr<=length(fcs)){
      lbl=paste(lbl,paste(fcs[ctr],rw[1,fcs[ctr]],sep=":"),sep=";");
      ctr=ctr+1;
    }
    lst[[r]] = rw |> dplyr::select(tidyr::all_of(fcs)) |> 
                 dplyr::bind_cols(tibble::tibble(z=rw$z[[1]],val=rw$vals[[1]],lbl=lbl));
  }
  lstAll[[i]] = dplyr::bind_rows(lst);
}
fcsAll = c(unique(fcsAll),"z","val","lbl");
tblAll = dplyr::bind_rows(lstAll) |> dplyr::select(tidyr::all_of(fcsAll));
cat(writeToStr_Dataframe(tblAll," "))


##--weight-at-size as an array
wtAtZ = paste0("
  x   m   z   val

");

