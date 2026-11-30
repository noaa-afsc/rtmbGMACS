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
1   allom_w_at_z2    [1;2]       male_allometry
2   allom_w_at_z2    [3;4]       female_allometry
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
strWtAtZ = paste0("
x m z val
M NA 27.5 6.042546977499755
M NA 32.5 10.011009497852507
M NA 37.5 15.427557559502173
M NA 42.5 22.52025557575892
M NA 47.5 31.517846015410633
M NA 52.5 42.64967051232375
M NA 57.5 56.14560762997858
M NA 62.5 72.23602248259222
M NA 67.5 91.15172510265924
M NA 72.5 113.12393544854505
M NA 77.5 138.3842535738596
M NA 82.5 167.16463389005406
M NA 87.5 199.69736273035716
M NA 92.5 236.2150386155637
M NA 97.5 276.950554759413
M NA 102.5 322.1370834512865
M NA 107.5 372.00806202827016
M NA 112.5 426.7971802047982
M NA 117.5 486.7383685711356
M NA 122.5 552.0657881055131
M NA 127.5 623.0138205710539
M NA 132.5 699.8170596896515
M NA 137.5 782.7103030018379
M NA 142.5 871.9285443353347
M NA 147.5 967.7069668162737
M NA 152.5 1070.2809363662248
M NA 157.5 1179.8859956359086
M NA 162.5 1296.7578583328802
M NA 167.5 1421.1324039058725
M NA 172.5 1553.2456725530515
M NA 177.5 1693.3338605253646
M NA 182.5 1841.6333156994838
F imm 27.5 6.37137081933432
F imm 32.5 10.200063791115777
F imm 37.5 15.264024924159214
F imm 42.5 21.716542765381224
F imm 47.5 29.707184395421194
F imm 52.5 39.38231320686664
F imm 57.5 50.88548731429998
F imm 62.5 64.35777499460514
F imm 67.5 79.93801021287385
F imm 72.5 97.76300353004687
F imm 77.5 117.96771892917113
F imm 82.5 140.6854240482807
F imm 87.5 166.04781928277708
F imm 92.5 194.18514983320918
F imm 97.5 225.22630379918277
F imm 102.5 259.2988987186333
F imm 107.5 296.5293584369313
F imm 112.5 337.04298180579417
F imm 117.5 380.9640044202084
F imm 122.5 428.4156543770662
F imm 127.5 479.5202028642076
F imm 132.5 534.3990102506099
F mat 27.5 6.5555950466903
F mat 32.5 10.639316329243142
F mat 37.5 16.108718370623446
F mat 42.5 23.15404023106713
F mat 47.5 31.962951954309656
F mat 52.5 42.72088884834887
F mat 57.5 55.61131127096905
F mat 62.5 70.81591213943688
F mat 67.5 88.51478636836012
F mat 72.5 108.88657173705012
F mat 77.5 132.1085677802541
F mat 82.5 158.3568374200666
F mat 87.5 187.80629480247347
F mat 92.5 220.63078193764616
F mat 97.5 257.0031361319705
F mat 102.5 297.0952497578366
F mat 107.5 341.07812358130496
F mat 112.5 389.121914623194
F mat 117.5 441.3959793427125
F mat 122.5 498.0689127887578
F mat 127.5 559.3085842512388
F mat 132.5 625.2821698556237
");
tblWatZ = readr::read_csv(strWatZ |> whitespace_groups_to_commas(),progress=FALSE,show_col_types=FALSE);
cap = "tblWatZ, a tibble describing weight at size by sex and maturity state."
kableExtra::kbl(tblWatZ,booktabs=TRUE,longtable=TRUE,caption=cap);
rm(cap,str);

