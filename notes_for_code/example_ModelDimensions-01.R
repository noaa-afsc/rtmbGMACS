##--set up model dimensions
dim_y = num_to_factor(1948:2025);             #--years
dim_s = num_to_factor(1:7);                   #--seasons
dim_f = text_to_factor(c("TCF","SCF","NMFS"));#--fleets
#--dim_r = text_to_factor(c("undetermined")); #--regions
#--dim_a = text_to_factor(c("undetermined")); #--cohort ages
#--dim_p = text_to_factor(c("undetermined")); #--post-molt ages
dim_x = text_to_factor(c("M","F"));           #--sexes
dim_m = text_to_factor(c("imm","mat"));       #--maturity states
dim_c = text_to_factor(c("ns","os"));         #--shell condition
dim_zc = seq(25,185,5);                       #--size bin cutpoints
dim_zb = calcBinCenters(dim_zc);              #--size bin centers

##--create expanded year/season dimensions tibble
dimsYS = tidyr::expand_grid(y=dim_y,s=dim_s);
##--create expanded fleet dimensions tibble
dimsF  = tidyr::expand_grid(f=dim_f);
##--create expanded population dimensions tibble
dimsPD = tidyr::expand_grid(x=dim_x,m=dim_m,c=dim_c,z=dim_zb) |> dplyr::select(x,m,c,z);
##--combine them all to get the expanded model dimensions tibble
dimsAll = create_model_dimensions(dimsYS,dimsF,dimsPD);
