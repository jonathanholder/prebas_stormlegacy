.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
# plotting and summary functions
source("r/functions.R")

#### SETTINGS ####


# use run for site number
runs <- 1:2 # runs, integer vector; need to be present in both scenarios

# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- "_psregrcorrected" #leave empty "" or use leading _






# scen2
# ~ baseline scenario
scen2name <- "nodist" 
distx2 <- 0 # disturbance switch 0/1
pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx2 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf2 <- "_psregrcorrected"




# summaries (means) of some variables of interest ####
# for all 

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")


# dist0<- c(av_gf[vkilled_tot==0, unique(id)], av_ps[V_killedstorm==0, unique(id)])
# 
# av_gf[id%in%dist0, range(vkilled_tot)]
# av_gf[id%in%dist0 & vkilled_tot>0]
# 
# av_gf[id==2160, ]
# 
# 
# av_ps[id%in%dist0, range(V_killedstorm)]
# av_gf[id%in%dist0 & vkilled_tot>0]


av_gf[, vkilled_tot:=max(vkilled_tot), by=id]
all <- c(av_gf[, unique(id)], av_ps[,unique(id)])
dist0<- c(av_gf[vkilled_tot==0, unique(id)], av_ps[V_killedstorm==0, unique(id)])
dist_all<- c(av_gf[vkilled_tot>0, unique(id)], av_ps[V_killedstorm>0, unique(id)])
dist5<- c(av_gf[vkilled_tot>0 & vkilled_tot<=5, unique(id)], av_ps[V_killedstorm>0 & V_killedstorm<=5, unique(id)])
dist10<- c(av_gf[vkilled_tot>5 & vkilled_tot<=10, unique(id)], av_ps[V_killedstorm>5 & V_killedstorm<=10, unique(id)])
dist20<- c(av_gf[vkilled_tot>10 & vkilled_tot<=20, unique(id)], av_ps[V_killedstorm>10 & V_killedstorm<=20, unique(id)])
dist20plus<- c(av_gf[vkilled_tot>20, unique(id)], av_ps[V_killedstorm>20, unique(id)])


dist_all%in%dist0

av_gf[, vkilled_tot:=max(vkilled_tot), by=id]


tocheck<- dist_all[1:154]
av_gf[id%in%tocheck]




length(all)
length(dist0)
length(dist_all)
length(dist5)
length(all)
length(all)


subsets <- c("all", "dist0", "dist_all", "dist5", "dist10", "dist20", "dist20plus")

sublist <- list(all=all, dist0, dist_all, dist5, dist10, dist20, dist20plus)
sublist[all]

str(sublist)



nruns <- length(runs)
sumdt <- data.table(year=rep(1998:2097, 2*nruns*length(subsets)), # rep years 140 times
                    scen=c(rep(scen1name, 100*nruns*length(subsets)), rep(scen2name, 100*nruns*length(subsets))), # rep scen each 7000 times 
                    run=rep(runs, each=100, 2*length(subsets)), # repeat runs 1:10
                    subset=rep(subsets, each=100*nruns, 2))

sumdt

wd<-  0.41*195.16571750 + 0.46*1.833353e+02 + 0.13*216.13110400 # approximated wood density based on pcrobas densities and approximate initial spec shares, kgC/m3
# NOTE: C content of deadwood decreases over time, see Mäkinen et al 2006. Good enough for now, though.

sumdt[year==2077 & scen=="nodist", .(run, subset)]


#subsets <- c("all", "dist0", "dist_all", "dist5", "dist10", "dist20", "dist20plus")


#varNames
for(runx in runs){
 #   runx<- 13

  runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
  load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
  mout <- moutxx
  
  sumdt[scen==scen1name & run==runx & subset=="all", v:=apply(mout[all,,"V",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen1name & run==runx & subset=="all", vrem:=apply(mout[all,,"VroundWood",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen1name & run==runx & subset=="all", deadw:=apply(mout[all,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen1name & run==runx & subset=="all", grossgrowth:=apply(mout[all,,"grossGrowth",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen1name & run==runx & subset=="all", cstock_standing:=apply(mout[all,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(all)/1000]
  sumdt[scen==scen1name & run==runx & subset=="all", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # sumdt[scen==scen1name & run==runx & subset=="all", v]
  # sumdt[scen==scen1name & run==runx & subset=="all", ]
  # sumdt[scen==scen1name & run==runx & subset=="all", cstock_standing]
  # sumdt[scen==scen1name & run==runx & subset=="all" & year<2003, cstock_standing]
  # sumdt[scen==scen1name & run==runx & subset=="all" & year<2003, cstock_tot]
  # points(sumdt[scen==scen1name & run==runx & subset=="all", cstock_tot], col="red", pch=2)
  # 
  # 
 
 
  ####
  sumdt[scen==scen1name & run==runx & subset=="dist0", v:=apply(mout[dist0,,"V",,1], 2, sum, na.rm=T)/length(dist0)]
  sumdt[scen==scen1name & run==runx & subset=="dist0", vrem:=apply(mout[dist0,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist0)]
  sumdt[scen==scen1name & run==runx & subset=="dist0", deadw:=apply(mout[dist0,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist0)]
  sumdt[scen==scen1name & run==runx & subset=="dist0", grossgrowth:=apply(mout[dist0,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist0)]
  sumdt[scen==scen1name & run==runx & subset=="dist0", cstock_standing:=apply(mout[dist0,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist0)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist0", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen1name & run==runx & subset=="dist_all", v:=apply(mout[dist_all,,"V",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", vrem:=apply(mout[dist_all,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", deadw:=apply(mout[dist_all,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", grossgrowth:=apply(mout[dist_all,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", cstock_standing:=apply(mout[dist_all,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_all)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen1name & run==runx & subset=="dist5", v:=apply(mout[dist5,,"V",,1], 2, sum, na.rm=T)/length(dist5)]
  sumdt[scen==scen1name & run==runx & subset=="dist5", vrem:=apply(mout[dist5,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist5)]
  sumdt[scen==scen1name & run==runx & subset=="dist5", deadw:=apply(mout[dist5,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist5)]
  sumdt[scen==scen1name & run==runx & subset=="dist5", grossgrowth:=apply(mout[dist5,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist5)]
  sumdt[scen==scen1name & run==runx & subset=="dist5", cstock_standing:=apply(mout[dist5,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist5)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist5", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen1name & run==runx & subset=="dist10", v:=apply(mout[dist10,,"V",,1], 2, sum, na.rm=T)/length(dist10)]
  sumdt[scen==scen1name & run==runx & subset=="dist10", vrem:=apply(mout[dist10,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist10)]
  sumdt[scen==scen1name & run==runx & subset=="dist10", deadw:=apply(mout[dist10,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist10)]
  sumdt[scen==scen1name & run==runx & subset=="dist10", grossgrowth:=apply(mout[dist10,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist10)]
  sumdt[scen==scen1name & run==runx & subset=="dist10", cstock_standing:=apply(mout[dist10,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist10)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist10", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen1name & run==runx & subset=="dist20", v:=apply(mout[dist20,,"V",,1], 2, sum, na.rm=T)/length(dist20)]
  sumdt[scen==scen1name & run==runx & subset=="dist20", vrem:=apply(mout[dist20,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist20)]
  sumdt[scen==scen1name & run==runx & subset=="dist20", deadw:=apply(mout[dist20,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist20)]
  sumdt[scen==scen1name & run==runx & subset=="dist20", grossgrowth:=apply(mout[dist20,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist20)]
  sumdt[scen==scen1name & run==runx & subset=="dist20", cstock_standing:=apply(mout[dist20,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist20)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist20", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen1name & run==runx & subset=="dist20plus", v:=apply(mout[dist20plus,,"V",,1], 2, sum, na.rm=T)/length(dist20plus)]
  sumdt[scen==scen1name & run==runx & subset=="dist20plus", vrem:=apply(mout[dist20plus,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist20plus)]
  sumdt[scen==scen1name & run==runx & subset=="dist20plus", deadw:=apply(mout[dist20plus,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist20plus)]
  sumdt[scen==scen1name & run==runx & subset=="dist20plus", grossgrowth:=apply(mout[dist20plus,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist20plus)]
  sumdt[scen==scen1name & run==runx & subset=="dist20plus", cstock_standing:=apply(mout[dist20plus,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist20plus)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist20plus", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  
  
  
  
  
  
  runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
  load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
  mout <- moutxx
  sumdt[scen==scen2name & run==runx & subset=="all", v:=apply(mout[all,,"V",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen2name & run==runx & subset=="all", vrem:=apply(mout[all,,"VroundWood",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen2name & run==runx & subset=="all", deadw:=apply(mout[all,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen2name & run==runx & subset=="all", grossgrowth:=apply(mout[all,,"grossGrowth",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen2name & run==runx & subset=="all", cstock_standing:=apply(mout[all,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(all)/1000]
  sumdt[scen==scen2name & run==runx & subset=="all", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # sumdt[scen==scen2name & run==runx & subset=="all", v]
  # sumdt[scen==scen2name & run==runx & subset=="all", ]
  # sumdt[scen==scen2name & run==runx & subset=="all", cstock_standing]
  # sumdt[scen==scen2name & run==runx & subset=="all" & year<2003, cstock_standing]
  # sumdt[scen==scen2name & run==runx & subset=="all" & year<2003, cstock_tot]
  # points(sumdt[scen==scen2name & run==runx & subset=="all", cstock_tot], col="red", pch=2)
  # 
  # 
  
  
  ####
  sumdt[scen==scen2name & run==runx & subset=="dist0", v:=apply(mout[dist0,,"V",,1], 2, sum, na.rm=T)/length(dist0)]
  sumdt[scen==scen2name & run==runx & subset=="dist0", vrem:=apply(mout[dist0,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist0)]
  sumdt[scen==scen2name & run==runx & subset=="dist0", deadw:=apply(mout[dist0,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist0)]
  sumdt[scen==scen2name & run==runx & subset=="dist0", grossgrowth:=apply(mout[dist0,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist0)]
  sumdt[scen==scen2name & run==runx & subset=="dist0", cstock_standing:=apply(mout[dist0,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist0)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist0", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen2name & run==runx & subset=="dist_all", v:=apply(mout[dist_all,,"V",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", vrem:=apply(mout[dist_all,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", deadw:=apply(mout[dist_all,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", grossgrowth:=apply(mout[dist_all,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", cstock_standing:=apply(mout[dist_all,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_all)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen2name & run==runx & subset=="dist5", v:=apply(mout[dist5,,"V",,1], 2, sum, na.rm=T)/length(dist5)]
  sumdt[scen==scen2name & run==runx & subset=="dist5", vrem:=apply(mout[dist5,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist5)]
  sumdt[scen==scen2name & run==runx & subset=="dist5", deadw:=apply(mout[dist5,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist5)]
  sumdt[scen==scen2name & run==runx & subset=="dist5", grossgrowth:=apply(mout[dist5,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist5)]
  sumdt[scen==scen2name & run==runx & subset=="dist5", cstock_standing:=apply(mout[dist5,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist5)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist5", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen2name & run==runx & subset=="dist10", v:=apply(mout[dist10,,"V",,1], 2, sum, na.rm=T)/length(dist10)]
  sumdt[scen==scen2name & run==runx & subset=="dist10", vrem:=apply(mout[dist10,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist10)]
  sumdt[scen==scen2name & run==runx & subset=="dist10", deadw:=apply(mout[dist10,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist10)]
  sumdt[scen==scen2name & run==runx & subset=="dist10", grossgrowth:=apply(mout[dist10,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist10)]
  sumdt[scen==scen2name & run==runx & subset=="dist10", cstock_standing:=apply(mout[dist10,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist10)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist10", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen2name & run==runx & subset=="dist20", v:=apply(mout[dist20,,"V",,1], 2, sum, na.rm=T)/length(dist20)]
  sumdt[scen==scen2name & run==runx & subset=="dist20", vrem:=apply(mout[dist20,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist20)]
  sumdt[scen==scen2name & run==runx & subset=="dist20", deadw:=apply(mout[dist20,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist20)]
  sumdt[scen==scen2name & run==runx & subset=="dist20", grossgrowth:=apply(mout[dist20,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist20)]
  sumdt[scen==scen2name & run==runx & subset=="dist20", cstock_standing:=apply(mout[dist20,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist20)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist20", cstock_tot:=cstock_standing+deadw*wd/1000] 
  
  sumdt[scen==scen2name & run==runx & subset=="dist20plus", v:=apply(mout[dist20plus,,"V",,1], 2, sum, na.rm=T)/length(dist20plus)]
  sumdt[scen==scen2name & run==runx & subset=="dist20plus", vrem:=apply(mout[dist20plus,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist20plus)]
  sumdt[scen==scen2name & run==runx & subset=="dist20plus", deadw:=apply(mout[dist20plus,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist20plus)]
  sumdt[scen==scen2name & run==runx & subset=="dist20plus", grossgrowth:=apply(mout[dist20plus,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist20plus)]
  sumdt[scen==scen2name & run==runx & subset=="dist20plus", cstock_standing:=apply(mout[dist20plus,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist20plus)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist20plus", cstock_tot:=cstock_standing+deadw*wd/1000] 
  

  print(paste("Sums for run", runx, "completed."))
}
sumdt

sumdt[year==2050 & scen=="dist" & subset=="all", ]

#fwrite(sumdt, file="data/multirunchecking/sums_regmgmt_dist0v1_v0.5_bothfxba.csv") #takes some time to complete...
#sumdt <- fread("data/multirunchecking/sums_regmgmt_dist0v1_v0.1.csv")
#sumdt <- fread("data/multirunchecking/sums_regmgmt_dist0v1_v0.2_addregrowth.csv")
#sumdt <- fread("data/multirunchecking/sums_regmgmt_dist0v1_v0.5_bothfxba.csv") #takes some time to complete...

# plotting means of corresponding runs of the two scenarios

# ggplot(data=sumdt[subset=="dist_all",], aes(x=year, y=v, col=as.factor(run), lty=as.factor(scen)))+
#   geom_line()+
#   ggtitle("V")
# 
# ggplot(data=sumdt[subset=="dist5"], aes(x=year, y=v, col=as.factor(run), lty=as.factor(scen)))+
#   geom_line()+
#   ggtitle("V")
# 
# ggplot(data=sumdt[subset=="dist20"], aes(x=year, y=v, col=as.factor(run), lty=as.factor(scen)))+
#   geom_line()+
#   ggtitle("V")
# 
# ggplot(data=sumdt[subset=="dist0"], aes(x=year, y=v, col=as.factor(run), lty=as.factor(scen)))+
#   geom_line()+
#   ggtitle("V")
# 
# 
# 
# 
# 
# 
# ggplot(data=sumdt, aes(x=year, y=deadw, col=as.factor(run), lty=as.factor(scen)))+
#   geom_line()+
#   ggtitle("deadwood")
# ggplot(data=sumdt, aes(x=year, y=grossgrowth, col=as.factor(run), lty=as.factor(scen)))+
#   geom_line()+
#   ggtitle("grossgrowth")
# 

# calculate difference between scenarios 
# scen 2 as baseline
diffdt <- data.table(year=rep(1998:2097, nruns*length(subsets)), run=rep(runs, each=100, length(subsets)), subset=rep(subsets, each=100*nruns))
# 
# for(runx in runs){
#   diffdt[run==runx, v:=sumdt[scen==paste(scen1name) & run==runx, v]-sumdt[scen==paste(scen2name) & run==runx, v]]
#   diffdt[run==runx, deadw:=sumdt[scen==paste(scen1name) & run==runx, deadw]-sumdt[scen==paste(scen2name) & run==runx, deadw]]
#   # diffdt[run==runx, soilc:=sumdt[scen==paste(scen1name) & run==runx, soilc]-sumdt[scen==paste(scen2name) & run==runx, soilc]]
#   diffdt[run==runx, grossgrowth:=sumdt[scen==paste(scen1name) & run==runx, grossgrowth]-sumdt[scen==paste(scen2name) & run==runx, grossgrowth]]
# }
# 
for(runx in runs){
  for(subsetx in subsets){
    
    # runx=1
    # subsetx=subsets[1]
    
    diffdt[run==runx & subset==paste0(subsetx),]
    diffdt[run==runx & subset==paste0(subsetx), v:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), v]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), v]]
    diffdt[run==runx & subset==paste0(subsetx), vrem:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), vrem]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), vrem]]
    diffdt[run==runx & subset==paste0(subsetx), deadw:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), deadw]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), deadw]]
    diffdt[run==runx & subset==paste0(subsetx), grossgrowth:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), grossgrowth]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), grossgrowth]]
    diffdt[run==runx & subset==paste0(subsetx), cstock_standing:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), cstock_standing]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), cstock_standing]]
    diffdt[run==runx & subset==paste0(subsetx), cstock_tot:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), cstock_tot]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), cstock_tot]]
  }
}


diffdt

# 
# ggplot()+
#   geom_line(data=diffdt[subset=="dist20plus"], aes(x=year, y=v, col=as.factor(run)))+
#   ggtitle(paste("Difference in mean Volume\n  baseline:", scen2name, "\n  deviating scenario:", scen1name))
# 
# ggplot()+
#   geom_line(data=diffdt, aes(x=year, y=deadw, col=as.factor(run)))+
#   ggtitle(paste("Difference in mean deadwood Volume\n  baseline:", scen2name, "\n  deviating scenario:", scen1name))
# 
# ggplot()+
#   geom_line(data=diffdt, aes(x=year, y=grossgrowth, col=as.factor(run)))+
#   ggtitle(paste("Difference in mean gross growth\n  baseline:", scen2name, "\n  deviating scenario:", scen1name))
# 


for(subsetx in subsets){
  #subsetx="all"
  diffdtx <- diffdt[subset==paste(subsetx), ]
  nx <-  length(eval(parse(text =subsetx)))
  
  eval(parse(text =subsetx))
  p_dv<- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=v, col=as.factor(run)))+
    geom_smooth(data=diffdtx[year>1999], aes(x=year, y=v), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)+
    ggtitle("mean volume (m3/ha")
  
  p_dvrem<- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=vrem, col=as.factor(run)))+
    geom_smooth(data=diffdtx[year>2000], aes(x=year, y=vrem), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)+
    ggtitle("mean harvested roundwood volume (m3/ha/a)")+
    #geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3)))
    annotate("label", x = 2070, y = 0.8*max(diffdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3))) 
  #p_dvrem <- annotate_figure(p_dvrem, top =paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)]),3))
  
  #p_dvrem <- annotate_figure(p_dvrem, left = text_grob(paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)]),3), color = "blue",
  #       hjust = 1, x = 1, face = "italic", size = 10))
  p_dvrem  
  
  p_ddw <- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=deadw, col=as.factor(run)))+
    geom_smooth(data=diffdtx[year>1999], aes(x=year, y=deadw), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)+
    ggtitle("mean deadwood volume (m3/ha)")
  
  p_dgg <- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=grossgrowth, col=as.factor(run)))+
    geom_smooth(data=diffdtx[year>1999], aes(x=year, y=grossgrowth), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)+
    ggtitle("mean gross growth (m3/ha/a)")
 
   p_dctot<- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=cstock_tot, col=as.factor(run)))+
    geom_smooth(data=diffdtx[year>1999], aes(x=year, y=cstock_tot), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)+
    ggtitle("mean C stock (t/ha)")
  
  
  p_dall<- ggarrange(p_dv, p_dvrem, p_dgg, p_ddw, p_dctot, nrow=2, ncol=3, common.legend = T, legend="bottom")
  p_dall<- annotate_figure(p_dall, top =paste0("Difference between scenarios \nbaseline: ", scen2name, ", deviating scenario: ", scen1name))
  p_dall<- annotate_figure(p_dall, top =text_grob(paste0(subsetx, " \n[N=", nx, "/", round(nx/2616*100, 1), "%]"), color = "darkred", size = 14))
  
  
  
  
  ggsave(p_dall, file=paste0("plots/scendiff_nod.v.d_", subsetx, addinf1,".pdf"), width=16, height=9)
  
}

library(qpdf)
plotfiles <- list()
for(subsetx in subsets){
  plotfiles <- append(plotfiles, paste0("plots/scendiff_nod.v.d_", subsetx, addinf1, ".pdf"))
}
subsetx <- "ALL"
pdf_combine(plotfiles, paste0("plots/scendiff_nod.v.d_", subsetx, addinf1,".pdf"))



###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
###############
# 
# 
# dim(mout)
# 
# 
# 
# 
# 
# 
# 
# 
# 
# ?ggarrange
# 
# 
# ## checking single run / individual site
# runx=5
# runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
# load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
# 
# mout<- pout$multiOut
# sx <- 38
# plot_site(sx)
# mout[sx,,"V",,1]
# mout[sx,,"N",,1]
# mout[sx,,37,,1]
# # ok, distthin is harvested!
# 
# # total dist removals:
# sum(mout[, 3, 37,,1])*pout$areas[1]/0.9/1e6
# 
# 
# 
# 
# 
# sx <- 200
# plot_site(sx)
# mout[sx,,"V",,1]
# mout[sx,,"N",,1]
# 
# 
# sx <- 300
# plot_site(sx)
# mout[sx,,"V",,1]
# mout[sx,,"N",,1]
# 
# 
# sx <- 2399
# plot_site(sx)
# mout[sx,,"V",,1]
# mout[sx,,"N",,1]
# 
# 
# sx <- 123
# plot_site(sx)
# 
# # cutAreas cols: target(1) simuation(2);tending target(3), sim(4);firstThin targ(5) sim(6)
# pout_regrfxba <- pout
# pout$cutAreas
# 
# # vast majority clearcuts, what about non-dist runs?
# 
# 
# scen2name <- "dist" 
# distx2 <- 1 # disturbance switch 0/1
# pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# mgmtx2 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
# addinf2 <- "_cutareas1"
# 
# runx=5
# runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
# load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
# pout_nodist <- pout
# 
# 
# 
# 
# 
# 
# 
# pout_nodist$cutAreas
# pout_regrfxba$cutAreas
# 
# 
# plot(pout_nodist$cutAreas[,2])
# points(pout_regrfxba$cutAreas[,2], col="red")
# # ok, very similar, that's not it
# 
# mout_nod<- pout_nodist$multiOut
# mout_dist<- pout_regrfxba$multiOut
# 
# mout_nodist[]
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# ?regionPrebas
# 
# 
# # hm. regrowth under canopy hevily suppressed, these won't contribute a lot to resilience.
# # what does increase growth is the fact that seemingly all sites that are disturbed after clearcut get initiated with all previously non-empty layers (i.e. including layer 1/4) with 2200 trees EACH (!)
# # bug. needs to be discussed with francesco.
# 
# av_gf<- fread("data/gfdat_laststage_v0.1.csv")
# av_ps<- fread("data/psdat_laststage_v0.1.csv")
# 
# hist(av_ps[V_killedstorm>10, sum(ba), by=id]$V1)
# qplot(y=av_ps[layer==1, V_killedstorm], x=av_ps[,sum(ba), by=id]$V1)
# qplot(y=av_ps[layer==1, V_killedstorm], x=av_ps[h>0,mean(h), by=id]$V1)
# qplot(y=av_ps[layer==1, V_killedstorm], x=av_ps[d>0,mean(d), by=id]$V1)
# qplot(y=av_ps[layer==1, V_killedstorm], x=av_ps[d>0,mean(d), by=id]$V1)
# 
# dc1max<- av_gf[maxdevclass==1, unique(id)] #without anything above
# dc2max<- av_gf[maxdevclass==2, unique(id)] #without anything above
# 
# sxx <- 2
# mout[dc1max[sxx],,"V", ,1 ]
# mout[dc2max[sxx],,"V", ,1 ]
# 
# 
# 
