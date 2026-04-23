# 
# .libPaths(c("/scratch/project_2000994/project_rpackages", .libPaths()))
# libpath <- .libPaths()[1]
# 
# .libPaths(c("/scratch/project_2000994/jholder/jhprebaspackage", .libPaths())) 
# libpath <- .libPaths()[1]
# library(devtools)
# vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
# install_github("jonathanholder/Rprebasso_jh", ref=vPREBAS, force = F)
# 
# 
# library(Rprebasso)
# library(ggplot2)
# library(data.table)
# library(readxl)
# library(ggpubr)
# library(tidyr)
# library(vegan)
# # install.packages("DescTools")
# library(DescTools)
# 
# 
# # plotting and summary functions
# setwd("/scratch/project_2000994/jholder/resonate_cs1/prebastest")
# 
# source("r/functions.R")
# 
# #### SETTINGS ####
# start <- Sys.time()
# nrepl <- 7
# runs <- 10 # runs, integer vector; need to be present in both scenarios
# # nrepl <- 1
# # runs <- 1 # r
# 
# 
# 
# # scen="NDNM"
# # distx1 <- 0 # disturbance switch 0/1
# # pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# # mgmtx1 <- "none" # mgmt regime options: "reg.none1-3", "none"
# # #mgmtx1 <- "reg.updt.none1-2" # mgmt regime options: "reg.none1-3", "none"
# # addinf1 <- "_ndistnomgmt_resonate"
# # runx1=1
# 
# # scen="BAU"
# # distx1 <- 0 # disturbance switch 0/1
# # pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# # #mgmtx1 <- "none" # mgmt regime options: "reg.none1-3", "none"
# # mgmtx1 <- "reg.updt.all" # mgmt regime options: "reg.none1-3", "none"
# # addinf1 <- "_d1_salvT_fixso"
# # runx1=2
# 
# distx1.5=F
# scen="basedist_nomgmtreact3"
# distx1 <- 1 # disturbance switch 0/1
# pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# #mgmtx1 <- "none" # mgmt regime options: "reg.none1-3", "none"
# mgmtx1 <- "reg.updt.full" # mgmt regime options: "reg.none1-3", "none"
# # addinf1 <- "_7repl10runs_protareas_distx1.5"
# # addinf1 <- "_7repl10runs_protareas_basedist"
# # addinf1 <- "_dwinit_pareas_1r1r"
# addinf1 <- "_nomgmtreact_7re10ru"
# 
# 
# 






# checking if corresponding prebas out exists
runxx <- 1
trunname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runxx)
file.exists(paste0("data/prebasout/pout_", trunname, ".Rdata"))


for(runx in runs){
  
  #### LOAD PREBAS OUTPUTS ####
  runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
  load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
  
  # 
  # 
  #runname <- "dist0_pharv0_mgmt.reg.updt.full_7repl1run_nomgmt_run1"
  #load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
  # 
  
  
  
  
  load("data/plotareas_v0.1.rData") # plot areas
  plotarea<- areasx[1]/nrepl
  disttab <- fread("data/disttab_v0.1.csv") # disturbed vol
  
  #### MISC INPUTS ####
  startyear=1991
  distyear=1994
  nsites <- dim(moutxx)[1]
  nyears <- dim(moutxx)[2]
  nrepl<- nsites/2616
  
  sites <- 1:nsites
  
  years <- startyear:(startyear+nyears-1)
  
  
  #### SITE LEVEL VARIABLES ####
  # one value per site & year
  
  #### --- directly obtainable
  
  ####################################################################################################################################
  # AGB: above-ground stemwood dryweight ####
  # + create out data.table
  biomass_dt<- data.table(apply(moutxx[,,"Wstem",,1], 1:2, sum, na.rm=T))
  colnames(biomass_dt) <- paste(startyear:(startyear+nyears-1))
  biomass_dt[, siteid:=1:nsites]
  biomass_dt_l<- data.table(gather(biomass_dt, key=year, value=AGB, 1:nyears, factor_key=FALSE))
  biomass_dt_l[, AGB:=AGB*2/1000] #convert to dry weight
  setkey(biomass_dt_l, siteid, year)
  
  out <- biomass_dt_l
  out[, year:=as.numeric(year)]
  out[, run:=runx]
  setcolorder(out, c(4,1,2,3))
  ####################################################################################################################################
  # AGB_rem: above-ground stemwood dryweight of removed trees (including harvest residues)
  harv_dt<- data.table(apply(moutxx[,,"Wstem",,2], 1:2, sum, na.rm=T))
  colnames(harv_dt) <- paste(startyear:(startyear+nyears-1))
  harv_dt[, siteid:=1:nsites]
  harv_dt_l<- data.table(gather(harv_dt, key=year, value=AGB_rem, 1:nyears, factor_key=FALSE))
  harv_dt_l[, AGB_rem:=AGB_rem*2/1000] #convert to dry weight & tons/ha
  setkey(harv_dt_l, siteid, year)
  
  out[, AGB_rem:=harv_dt_l[, AGB_rem]]  ####################################################################################################################################
  # AGB_rem_m3: above-ground stemwood dryweight of removed trees (including harvest residues)
  harv_dt<- data.table(apply(moutxx[,,"V",,2], 1:2, sum, na.rm=T))
  colnames(harv_dt) <- paste(startyear:(startyear+nyears-1))
  harv_dt[, siteid:=1:nsites]
  harv_dt_l<- data.table(gather(harv_dt, key=year, value=AGB_rem, 1:nyears, factor_key=FALSE))
  harv_dt_l[, AGB_rem:=AGB_rem*2/1000] #convert to dry weight & tons/ha
  setkey(harv_dt_l, siteid, year)
  
  out[, AGB_rem_m3:=harv_dt_l[, AGB_rem]]
  
  
  ####################################################################################################################################
  # PH: Percent Harvested (percentage)
  out[, PH:=ifelse(AGB_rem>0 & AGB>0, AGB_rem/(AGB+AGB_rem)*100, 0)] # thinning: if there are removals and still something standing
  out[, PH:=ifelse(AGB_rem>0 & AGB==0, 100, PH)] # cc: if there are removals on nothing remaining, harv_share=1
  
  
  ####################################################################################################################################
  # ACS: above-ground stemwood C stock
  x_dt<- data.table(apply(moutxx[,,"Wstem",,1], 1:2, sum, na.rm=T))
  colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
  x_dt[, siteid:=1:nsites]
  x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
  setkey(x_dt_l, siteid, year)
  out[, ACS:=x_dt_l[, xvar/1000]] # tons/ha
  
  ####################################################################################################################################
  # GS: growing stock (stemwood, m3/ha)
  x_dt<- data.table(apply(moutxx[,,"V",,1], 1:2, sum, na.rm=T))
  colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
  x_dt[, siteid:=1:nsites]
  x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
  setkey(x_dt_l, siteid, year)
  out[, GS:=x_dt_l[, xvar]] # tons/ha
  
  ####################################################################################################################################
  # TP: timber production (harvests in t/ha dry weight)
  x_dt<- data.table(apply(moutxx[,,"WroundWood",,1], 1:2, sum, na.rm=T))
  colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
  x_dt[, siteid:=1:nsites]
  x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
  setkey(x_dt_l, siteid, year)
  out[, TP:=x_dt_l[, xvar*2/1000]] # tons/ha
  
  ####################################################################################################################################
  # TP: timber production (harvests in t/ha dry weight)
  x_dt<- data.table(apply(moutxx[,,"VroundWood",,1], 1:2, sum, na.rm=T))
  colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
  x_dt[, siteid:=1:nsites]
  x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
  setkey(x_dt_l, siteid, year)
  out[, TP_m3:=x_dt_l[, xvar*2/1000]] # tons/ha
  
  ####################################################################################################################################
  # WFP: wood fuel production (tons drywheight/ha)
  # NOTE: harvest residues/energy wood now collected in all stands with mgmt, i.e. rather potential than real harvests.
  x_dt<- data.table(apply(menergyxx[,,,2], 1:2, sum, na.rm=T))
  colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
  x_dt[, siteid:=1:nsites]
  x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
  setkey(x_dt_l, siteid, year)
  out[, WFP:=x_dt_l[, xvar]*2/1000] # tons/ha
  
  ####################################################################################################################################
  # FP: forest productivity / gross growth (m3/ha/y)
  x_dt<- data.table(apply(moutxx[,,"grossGrowth",,1], 1:2, sum, na.rm=T))
  colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
  x_dt[, siteid:=1:nsites]
  x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
  setkey(x_dt_l, siteid, year)
  out[, FP:=x_dt_l[, xvar]] # tons/ha
  
  ####################################################################################################################################
  # DW: deadwood (m3/ha)
  x_dt<- data.table(apply(moutxx[,,"DeadWoodVolume",,1], 1:2, sum, na.rm=T))
  colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
  x_dt[, siteid:=1:nsites]
  x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
  setkey(x_dt_l, siteid, year)
  out[, DW:=x_dt_l[, xvar]] # tons/ha
  
  ####################################################################################################################################
  # FC: forest cover (%) -- well...
  out[, FC:=100] # tons/ha
  
  ####################################################################################################################################
  # TSI: tree species identity, here: number of tree species present
  # NOTE: instructions: Tree species identity (number of individuals/species) -- this is not a single variable, though.
  tsitab<- data.table(siteid=rep(1:nsites, nyears*6), year=rep(years, 6, each=nsites)) # data table with slot for each site, layer, year 
  tsitab[, spec:=c(moutxx[,,"species", ,1])] # add species
 # length( moutxx[,,"N", ,1])
 # nrow(tsitab) 
 tsitab[, n:=c(moutxx[,,"N", ,1])] # add N
  tsitab[, dbh:=c(moutxx[,,"D", ,1])] # add N
  tsitab[, h:=c(moutxx[,,"H", ,1])] # add N
  tsitab[, v:=c(moutxx[,,"V", ,1])] # add N
  tsitab[, age:=c(moutxx[,,"age", ,1])] # add N
  
  tsitab[siteid==1, age ]
  
  
  # tsitab[siteid>18010 & year==2000,]
  # 
  # 
  
  
  tsitab2<- tsitab[, sum(n), by=.(spec, year, siteid)] # sum up for site & spec
  # resulting dt has no entries for non-present species
  # tsitab2[siteid==2399 &year==1991, ]
  
  # create dt with n=0
  tsitab0 <- data.table(siteid=rep(1:nsites, nyears*3), year=rep(years, 3, each=nsites), spec=rep(1:3, each=nsites*nyears), n0=0)
  setkey(tsitab0, siteid, year, spec)
  setkey(tsitab2, siteid, year, spec)
  
  tsitab3 <- tsitab2[tsitab0, ] # merge, so there's slot for each spec at each site
  tsitab3[, n:=ifelse(is.na(V1), 0, V1)]
  
  # create out vars per species
  out[, TSI_pine:=tsitab3[spec==1, n]]
  out[, TSI_spruce:=tsitab3[spec==2, n]]
  out[, TSI_decid:=tsitab3[spec==3, n]]
  
  out[, TSI:=sum(as.numeric(TSI_pine>0) + as.numeric(TSI_spruce>0) + as.numeric(TSI_decid>0)), by=.(run, siteid, year)]
  
  
  ####################################################################################################################################
  # TR: Tree richness / Shannon index
  # based on species N
  out[, TR:=diversity(c(TSI_pine, TSI_spruce, TSI_decid), index="shannon"), by = 1:nrow(out)]
  
  
  ####################################################################################################################################
  # SDT: Structural diversity of trees, Gini
  # SDT_ba based on tree ba, weighed by layer n
  # SDT_vol based on tree stem voulme, weighed by layer n
  
  # use tsitab from above
  
  #tsitab<- data.table(siteid=rep(1:nsites, nyears*6), year=rep(years, 6, each=nsites)) # data table with slot for each site, layer, year 
  
  
  tsitab<- data.table(siteid=rep(1:nsites, nyears*6), year=rep(years, 6, each=nsites), layer=rep(1:6, each=nsites*nyears)) # data table with slot for each site, layer, year 
  
  tsitab<- data.table(siteid=rep(1:nsites, each=nyears*6), year=rep(years, nsites, each=6), layer=rep(1:6, nsites*nyears)) # data table with slot for each site, layer, year 
  
  c(moutxx[,,"siteID", ,1])
  
  tsitab[, spec:=c(moutxx[,,"species", ,1])] # add species
  # length( moutxx[,,"N", ,1])
  # nrow(tsitab) 
  
  #tsitab[siteid==1 & year<2000, ]
  tsitab[siteid==1 & year==2000, ]
  
  
  
  ####### getting too messy (19/9/24)
  # ---> recycle brosock mout_to_dt funtion  
  
  
  
  mout_to_dt <- function(vars, moutxx=mout){ #function to convert $multiOut to data.table at layer level. species included by default, all other vars need to be indicated either numerically or by varName code
    dtx <- setDT(melt(moutxx[,,"species",,1]))
    setnames(dtx, "value", "species")
    setkey(dtx, site, year, layer)
    for(varx in vars){
      #varx=30
      dtt<- setDT(melt(moutxx[,,varx,,1]))
      setkey(dtt, site, year, layer)
      dtx <- dtt[dtx,]
      
      if(is.numeric(varx)) setnames(dtx, "value",   names(moutxx[1,1,,1,1])[varx]) # name var by varnames if varx defined numerically
      if(is.character(varx)) setnames(dtx, "value", varx) # if var is defined by character, use that directly
    }
    dtx[, layer:=as.factor(substr(layer, 7,8))]
    return(dtx)
  }
  
  
 tsitabx<-  mout_to_dt(c("N", "D", "H", "V", "age"), moutxx)
  
  tsitabx[,year:= year+1990]
 
  
  
  
  
  
  # c(moutxx[,,"N", ,1])
  # 
  # tsitab[, n:=c(moutxx[,,"N", ,1])] # add N
  # tsitab[, dbh:=c(moutxx[,,"D", ,1])] # add N
  # tsitab[, h:=c(moutxx[,,"H", ,1])] # add N
  # tsitab[, v:=c(moutxx[,,"V", ,1])] # add N
  # tsitab[, age:=c(moutxx[,,"age", ,1])] # add N
  # 
  tsitabx[,regenerating:=ifelse(sum(D)==0, 1, 0), by=.(site, year)]
  tsitabx[species==1, firstpinelayer:=min(as.numeric(layer)), by=.(site,year)]
  tsitabx[site==555 & year==2024,]
  
  
  tsitabx[regenerating==1 & species==1, N:=1]
  tsitabx[regenerating==1 & species==1, D:=1]
  tsitabx[regenerating==1 & species==1, V:=1]
  
  ginitab_treeba<- tsitabx[, DescTools::Gini(pi*(D/200)^2, N, unbiased=FALSE), by=.(site, year)] # used by Björn
  tsitabx[, vtree:=V/N]
  tsitabx[is.nan(vtree), vtree:=0]
  
    ginitab_vtree<- tsitabx[, DescTools::Gini(vtree, N, unbiased=FALSE), by=.(site, year)] # used by Björn
  
    
    
    tsitabx[site==109 & year>1999 & year<2010, ]
    ginitab_vtree[site==109 & year<2010, ]  
    ginitab_treeba[site==109 & year<2010, ]  
    
    ginitab_vtree[is.nan(V1), V1 := 0]
    ginitab_treeba[is.nan(V1), V1 := 0]
    
    ginitab_treeba[V1<0, mean(V1)]# rounding/binary storage, set these to 0
    ginitab_treeba[V1<0, V1:=0]
    
    
    
    #   
#   
#   
# 
#   tsitab[, DescTools::Gini(pi*(dbh/200)^2, n, unbiased=FALSE), by=.(siteid, year)]
#   
#   tsitab[siteid<110& year==1991, Gini(pi*(dbh/200)^2, n, unbiased=FALSE), by=.(siteid, year)]
#   
#   
#   
#   tsitab[siteid==109& year==1991, .(n,dbh),by=.(siteid, year)]
#   
#   # dbh =0 in all layers in site 109, and all sites below siteid 109 run fine / problem if all weights are 0??
#   
#   tsitab[, table(is.na(n))]
#   tsitab[, table(is.na(dbh))]
#   
#   Gini(c(0,0,1), c(0,0,1), unbiased=FALSE)
#   
#   
#   tsitab[siteid==108 & year==1991, sum(dbh)==0, by=.(siteid, year)]
# 
#   tsitab[siteid==109, ]
#   
#   
#    tsitab[siteid==1 & year==1991, .(dbh,n), by=.(siteid, year)]
#    
#    
#    tsitab[,regenerating:=ifelse(sum(dbh)==0, 1, 0), by=.(siteid, year)]
#    tsitab[regenerating==1 & spec==1, dbh:=1]
#    tsitab[regenerating==1 & spec==1, n:=1]
#   
#    tsitab[year==1991 & siteid==109, ]
#    
#    
#    tsitab[regenerating==1, ]
#     
#    tsitab[year==1991 & siteid==109, DescTools::Gini(pi*(dbh/200)^2, n, unbiased=FALSE), by=.(siteid, year)]
#    
#    ginitab_treeba<- tsitab[, DescTools::Gini(pi*(dbh/200)^2, n, unbiased=FALSE), by=.(siteid, year)] # used by Björn
#    
#    
#    
#    
#   
#   Gini(pi*(tsitab[, dbh, by=.(siteid, year)]$dbh/200)^2, tsitab[, n, by=.(siteid, year)]$n, unbiased=FALSE)
#   tsitab[, mean(n), by=.(siteid, year)]
#   
#   tsitab[siteid<3, n, by=.(siteid, year)]
#   
#   
#   DescTools::Gini(c(1,1,3,3,4), c(100,200,300,400,500), unbiased=FALSE)
#   
#   
# tsitab[, is.vector(n), by=.(siteid, year)]
#   #ginitab_dbh<- tsitab[, Gini(dbh, n, unbiased=FALSE), by=.(siteid, year)] 
#   #ginitab_h<- tsitab[, Gini(h, n, unbiased=FALSE), by=.(siteid, year)]
  # tsitabx[, vtree:=V/N]
  # ginitab_vtree<- tsitab[siteid==1, Gini(vtree, n, unbiased=FALSE), by=.(siteid, year)]
  # 
  # ?Gini
  
  setkey(ginitab_treeba, site, year)
  setkey(ginitab_vtree, site, year)
  
  out[, SDT_ba:=ginitab_treeba[, V1]]
  out[, SDT_vol:=ginitab_vtree[, V1]]
  
  
  
  
  
  
  
  
  ####################################################################################################################################
  # DV: directly damaged stemwood volume
  
  pareatab<- fread("data/protectedareas_idtab.csv") #protected areas flag
  setkey(pareatab, id)
  # pareatab[id==713, ]
  mgmt_switch <- pareatab[, rep(ifelse(protected==T, 0, 1), each=nrepl)]
  #pareatab[, ifelse(protected==T, 0, 1)][713]
  
  # mgmt_switch[713]
  setkey(out, siteid, year)
  # rep(mgmt_switch, each=nyears)[(713*100):(713*100+99)]
  # nrow(out)
  
  out[, FMS:=rep(mgmt_switch, each=nyears)]
  
  
  
  
  
  ####################################################################################################################################
  # # DV: directly damaged stemwood volume
  setkey(disttab, id)
  range(disttab$id)
  
  dtabx0 <- out[, .(year, siteid)]
  dtabx <- data.table(siteid=disttab[, site_exprepl(id)], DV=disttab[, rep(distv, each=nrepl)])
  dtabx[, year:=distyear]
  
  setkey(dtabx0, siteid, year)
  setkey(dtabx, siteid, year)
  dtabx0[dtabx,]
  dtabx1<- dtabx[dtabx0, ]
  setkey(dtabx1, siteid, year)
  dtabx1[year==1994, hist(DV)]
  out[, DV:=dtabx1[, DV]]
  
  out[is.na(DV), DV:=0]
  if(distx1.5) out[, DV:=1.5*DV]
  
  #   out[siteid==2861 & year%in%c(1993:1995), ]
  #   
  #   
  # out[siteid%in%site_exprepl(20)[1], GS]
  # 
  #   disttab
  # setkey(outx, siteid)
  # 
  # 
  # outx2 <- dtabx[outx, ] # joining
  # setcolorder(outx2, c(1,3:20,2))
  # dim(outx2)
  # outx2[is.na(DV), DV:=0]
  # out[, DV:=0]
  # key(out)
  # out[year==1994, ] <- outx2
  # 
  # 
  # out[year==1994, range(run)]
  # 
  # #out[year==1994, DV:=] # needs pre-dist V -in year of dist, its effects are already there (e.g. cc)
  # 
  # ####################################################################################################################################
  # # RDV: share of stemwood volume directly damaged
  out[year==1994, RDV:=pmin(out[year==1994, DV]/out[year==1993, GS],1)] # needs pre-dist V -in year of dist, its effects are already there (e.g. cc)
  # #SDT_ba      SDT_vol DV RDV
  # out[is.na(SDT_ba), SDT_ba:=0]
  # out[is.na(SDT_vol), SDT_vol:=0]
  # out[is.na(DV), DV:=0]
  # out[is.na(RDV), RDV:=0]
  
  #out[siteid==333, plot(GS)]
  ####################################################################################################################################
  #### RV: PUKKALA RECREATION & BEAUTY SCORES (1:10)
  
  # vars:
  # dg: ba-weighted mean dbh // dbh
  # N: N, 5000 below 1.3m
  # age: ba-weighted mean
  # vpine
  # vdec
  # D: 1 if dominant h > 10
  # age & dbh tree-ba weighted averages
  # --> 
  setnames(tsitabx, c("D", "H", "N", "V", "site", "species"), c("dbh", "h", "n", "v", "siteid", "spec"))
  #setnames(tsitabx, "V", "v")
  
  tsitab <- tsitabx
  tsitab[, treeba:=pi*(dbh/200)^2] # tree ba
  tsitab[, totba:=sum(treeba*n), by=.(siteid, year)] # total ba
  # sum(moutxx[333, 1, "BA", ,1]) # ok
  tsitab[, age_wmean:=sum(age*treeba*n)/totba, by=.(siteid, year)] # basal area-weighted mean age
  tsitab[, dbh_wmean:=sum(dbh*treeba*n)/totba, by=.(siteid, year)] # basal area-weighted mean dbh
  tsitab[, h_dom:=max(h), by=.(siteid, year)] # dominant height (max layer height)
  setkey(tsitab, siteid, year)
  # add to out
  out[, age_wmean:=tsitab[, mean(age_wmean), by=.(siteid, year)]$V1]
  out[, dbh_wmean:=tsitab[, mean(dbh_wmean), by=.(siteid, year)]$V1]
  out[, nstems:=tsitab[, sum(n), by=.(siteid, year)]$V1]
  out[, h_dom:=tsitab[, mean(h_dom), by=.(siteid, year)]$V1]
  
  
  
  # species-level V required (pine & deciduous), adapted from same procedure for N above
  vtab1<- tsitab[, sum(v), by=.(spec, year, siteid)] # sum up for site & spec
  # resulting dt has no entries for non-present species
  # create dt with n=0
  vtab0 <- data.table(siteid=rep(1:nsites, nyears*3), year=rep(years, 3, each=nsites), spec=rep(1:3, each=nsites*nyears), n0=0)
  setkey(vtab0, siteid, year, spec)
  setkey(vtab1, siteid, year, spec)
  vtab2 <- vtab1[vtab0, ] # merge, so there's slot for each spec at each site
  vtab2[, v:=ifelse(is.na(V1), 0, V1)]
  setkey(out, siteid, year)
  
  # create out v per species
  out[, vpine:=vtab2[spec==1, v]]
  out[, vspruce:=vtab2[spec==2, v]]
  out[, vdecid:=vtab2[spec==3, v]]
  out[siteid==333 & year==1991,]
  
  out[, nstems:=ifelse(h_dom==0, 5000, nstems)] # below 1.3m: n + 5000, always 0 here...
  out[is.na(age_wmean), age_wmean:=0]
  out[is.na(dbh_wmean), dbh_wmean:=0]
  out[, beauty:=4.471+0.06450*dbh_wmean-0.0001745*nstems+0.006439*vpine*(h_dom>10) + 0.005733*vdecid*(h_dom>10)] # 'beauty' equation
  out[, RV:=3.551+0.02988*age_wmean-0.0001712*nstems+0.006600*vpine*(h_dom>10) + 0.003783*vdecid*(h_dom>10)] # 'recreation' equation
  
  # 
  # 
  # out[siteid==333 & year==(1991+17),]
  # out[siteid==333, beauty]
  # 
  # out[siteid==333, plot(beauty, type="l", col="darkgreen")]
  # out[siteid==333, lines(REC, col="orange")]
  # 
  # out[siteid==222, plot(dbh_wmean, type="l", col="darkgreen")]
  # out[siteid==333, plot(age_wmean, type="l", col="darkgreen")]
  # 
  # 
  # 
  # plot(out[, mean(beauty), by=year], ylim=c(0,10), type="l", col="darkgreen")
  # lines(out[, mean(REC), by=year], col="orange")
  # 
  # hist(out[year==1991, beauty])
  # hist(out[year==2090, beauty])
  # 
  
  
  # NWP: Non-wood forest productivity, here: berry shrub biomass
  # # as potential for berry productivity
  # 
  # gvxx["Wag_srhb",,]
  # dim(gvxx)
  # 
  # 
  # gvxx["Wag_srhb",,]
  
  x_dt<- data.table(gvxx["Wag_srhb",,])
  colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
  x_dt[, siteid:=1:nsites]
  x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
  setkey(x_dt_l, siteid, year)
  # 
  # plot(x_dt_l[siteid==999, xvar])
  # range(x_dt_l[, xvar])
  # 
  
  out[, NWP:=x_dt_l[, xvar]*2/1000] # conv to dryweight
  
  
  out
  
  out[, c("age_wmean", "dbh_wmean", "nstems", "h_dom", "vpine", "vspruce", "vdecid", "beauty"):=NULL]  
  
  names(out)
  out[, range(PH)]
  ####################################################################################################################################
  ####################################################################################################################################
  ####################################################################################################################################
  
  
  #### STUDY AREA LEVEL VARS ####
  
  #### WEATHER DATA ####
  load("data/weather_aoimeans_91-2090_r26_canesm.Rdata")
  
  # resamples weather, but with set.seed(25), i.e. reproducible. 25 based on mean of resampled data as close as possible to original mean
  nwet<- weather_resample_yos30.100(tair, par, precip, vpd, co2)
  # R doesn't allow for multiple return objects in funcitons, so these are returned as a list...
  tair <- nwet$tair
  precip <- nwet$precip
  
  tair2 <- data.table(t=tair, year=rep(1991:2090, each=365))
  precip2 <- data.table(p=precip, year=rep(1991:2090, each=365))
  
  #### AAT = average annual tamperature, calculated from dealy means here #### 
  
  out_studlvl <- tair2[, mean(t), by=year]
  setnames(out_studlvl, "V1", "AAT")
  
  ####  AAP = avg annual precipitation #### 
  out_studlvl[, AAP:=precip2[, sum(p), by=year]$V1]
  
  
  
  ####  FDW: forest damage by windstorms (ha/year) #### 
  # three classes: <4 (no mgmt reaction), 4-20 (potentially salvalge logged (only)), <20m3 disturbed (salvage logging + extended mgmt reaction)
  
  distv_low_ids<- disttab[distv<4, id]
  distv_mid_ids<- disttab[distv>=4 & distv<20, id]
  distv_high_ids<- disttab[distv>=20, id]
  
  out_studlvl[, FDW_nomgmt:=ifelse(year==1994, length(distv_low_ids)*areasx[1], 0)]
  out_studlvl[, FDW_salvlog:=ifelse(year==1994, length(distv_mid_ids)*areasx[1], 0)]
  out_studlvl[, FDW_extmgmtreact:=ifelse(year==1994, length(distv_high_ids)*areasx[1], 0)]
  
  ####  BIODIVERSITY INDICATORS #### 
  # share of suitable habitat sites for six indicator species (5 birds + flying squirrel)
  
  hsithreshfun <- function(x, thresh=0.5){sum(x>=thresh)} # set threshold here; returns n of plots over theshold
  
  out_studlvl[, HSI_caper:=apply(bioindxx$HSIcaper, 2, hsithreshfun)/nsites] #share of suitable sites
  out_studlvl[, HSI_hg:=apply(bioindxx$HSIhg, 2, hsithreshfun)/nsites]
  out_studlvl[, HSI_ttwo:=apply(bioindxx$HSIttwo, 2, hsithreshfun)/nsites]
  out_studlvl[, HSI_lswo:=apply(bioindxx$HSIlswo, 2, hsithreshfun)/nsites]
  out_studlvl[, HSI_ltt:=apply(bioindxx$HSIltt, 2, hsithreshfun)/nsites]
  out_studlvl[, HSI_sfs:=apply(bioindxx$HSIfs, 2, hsithreshfun)/nsites]
  names(out_studlvl)
  
  
  print(paste0("Run ", runx, " done. Runtime: ", Sys.time()-start))
  # print(paste0("Object size site-level: ", object.size(out)/10e9, "MB."))
  # print(paste0("Object size study area-level: ", format(object.size(out_studlvl), units="MiB")))
  
  
  if(runx==1) out_all <- out
  if(runx>1) out_all <- rbind(out_all, out)
  fwrite(out_all, file=paste0("data/aa_resout_", scen, "_plvl.csv"))
  
  if(runx==1) out_all_sl <- out_studlvl
  if(runx>1) out_all_sl <- rbind(out_all_sl, out_studlvl)
  fwrite(out_all_sl, file=paste0("data/aa_resout_", scen, "_salvl.csv"))
  
  # 
  # 
  # rep<- fread(paste0("data/aa_resout_", scen, "_plvl.csv"))
  # res<- fread(paste0("data/aa_resout_", scen, "_salvl.csv"))
  # 
  
  
}



# TO DO: 
# delete process vars
# check consistency
# include loop & col for runs
# check if this works with replicates




