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

#pout_dist0_pharv0_mgmt.reg.none1-3_cc.cutarea2_run20.Rdata
# # use run for site number
# nrepl <- 7
# runs <- 1:10 # runs, integer vector; need to be present in both scenarios
# #runs <- c(2,4,5,7:9)
# # scen1
# scen1name <- "dist"
# distx1 <- 1 # disturbance switch 0/1
# pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# #mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
# mgmtx1 <- "reg.updt.full" # mgmt regime options: "reg.none1-3", "none"
# #mgmtx1 <- "reg.updt.none1-2" # mgmt regime options: "reg.none1-3", "none"
# #addinf1 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
# #addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _
# #addinf1 <- "_mgmtno12_7repl5runs"
# addinf1 <- "_7repl10runs_salv.thresh4_mgmtreact.share0.15_basedist"
# dist_x_1.5 <- F
# salvlog.thresh <- 4
# #pout_dist0_pharv0_mgmt.reg.updt.full_7repl10runs_nosalv_nomgmtreact_run6.Rdata
# # subsetx="all"
# #load(paste0("plots/plotobjs_absolute_", addinf1, "_", subsetx, ".Rdata"))
# 
# distyear <- 4# year of disturbance (yos)
# mgmtreact.period <- 2 # n years of salvage logging/prioritisation of intensively disturbed sites (or those sites earmarked....)
# 
# #mgmtreact.share <- 0.23
# mgmtreact.share <- 0.15
# 
# mgmtreact.rand <- F
# 
# harv.overshoot <-  2.25e6 # missmatch between harvest limit and realised harvests (m3); as thinning matrix induced removal of directly damaged volume over harvprio.thres ia applied even after tapio-based management stops due to harvlim being met.
# # differs btw different settings of mgmtreact.share and especially salvlog.thresh.
# 
# # mgmtreact.share <- 0.15, salvlog.thresh = 4: # --> 2.25e6
# # mgmtreact.share <- 0.23, salvlog.thresh = 4: # --> 1.7e6
# # mgmtreact.share <- 0.23, salvlog.thresh = 4: dist_x_1.5=T --> 3.2e6
# 
# # mgmtreact=F: --> 5.8e6
# 
# 



# 



disttab <- fread("data/disttab_v0.1.csv")
disttabx <- disttab[distv>=salvlog.thresh,] # subset oreder list of disturbed sites > salvlog.thresh
hprio_ids<-  disttabx[, id][1:(round(nrow(disttabx)*mgmtreact.share))] # extract ids, apply share
if(dist_x_1.5==T){
  disttabx <- disttab[distv*1.5>=salvlog.thresh,] # subset oreder list of disturbed sites > salvlog.thresh
  hprio_ids<-  disttabx[, id][1:(round(nrow(disttabx)*mgmtreact.share))] # extract ids, apply share
}


sites_harvprio <-  site_exprepl(hprio_ids) # 



# checking if corresponding prebas out exists
runx <- 1
trunname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
file.exists(paste0("data/prebasout/pout_", trunname, ".Rdata"))



# ##### SINGLE RUN CHECKING ####
#  runx <- 1
# #
# distx1 <- 1
#     runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
#   load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
# 


# 
# #
# # any(is.na(moutxx[,, "V", , 1]))
# #sites_dist
# 
# # totharvxx[3]-harvlimxx[3]
# #
# #15   18   20   27   32   38   45   57   62   70   74   80   82   88  108  130  150  154  157  158  159  160  161  165  170  175  187  196  198
# #[30]  199  200  201  202  203  204  205  206  207  208  209  210  213  214  215  216  217  219  221  222  224  225  226  227  228  229  230  232  234
# #[59]  237  247  251  252  256  267  286  288  289  291  292  294  295  296  297  298  299  300
# plot(totharvxx)
# lines(harvlimxx, col="red")
# cutareasxx[1:10,]
# 
# source("r/functions.R")
# 
# mout <- moutxx
# x<- site_exprepl(38)
# x
# plot_site(x[1])
# plot_site(x[2])
# plot_site(x[3])
# plot_site(x[4])
# plot_site(x[5])
# 
# mout[x[1], 3, 37,,1]
# mout[x[1], 3, 30,,2]
# mout[x[1], 2, 30,,1]
# mout[x[1], 3, 8,,1]
# mout[x[1], , 8,,1]
# 
# 
# 
# 
# y<- site_exprepl(18) # low intens dist
# y
# mout[y[1], 3, 37,,1]
# mout[y[1], 3, 30,,2]
# mout[y[1], 2, 30,,1]
# mout[y[1], 3, 30,,1]
# mout[y[1], ,8,,1]
# 
# #?? cc in yos?
# regrowfact=0.5
# load(paste0("data/thinmat_dists_v0.4_psgf_rgrfact", regrowfact, ".Rdata"))#thinmat_dists_v0.4_psgf
# 
# thinmat_dists_v0.4_psgf[18,,]
# 
# 



# 
# plot_site(300, moutxx)
# plot_site(2399, moutxx)
# 


# 
# 


#### END SINGLE RUN CHECKING ###
#### continuing... ####
addinfx <- "" #addinf1# "_d1_salvT_fixso"

# scen2
# ~ baseline scenario
scen2name <- "nodist" 
distx2 <- 0 # disturbance switch 0/1
pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
#mgmtx2 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
mgmtx2 <- mgmtx1#"reg.updt.none1-2" # mgmt regime options: "reg.none1-3", "none"
#addinf2 <- "_salvlogyos3-5_ccarea.25y*1.6"
#addinf2 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
addinf2 <- addinf1 #"_d1_salvT_fixso"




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


all <- c(site_exprepl(c(av_gf[, unique(id)], av_ps[,unique(id)])))
dist_0<- c(site_exprepl(c(av_gf[vkilled_tot==0, unique(id)], av_ps[V_killedstorm==0, unique(id)])))
dist_all<- c(site_exprepl(c(av_gf[vkilled_tot>0, unique(id)], av_ps[V_killedstorm>0, unique(id)])))
#dist5<- c(av_gf[vkilled_tot>0 & vkilled_tot<=5, unique(id)], av_ps[V_killedstorm>0 & V_killedstorm<=5, unique(id)])


if(dist_x_1.5==T){
  dist_nosalv <- site_exprepl(disttab[distv>0 & distv*1.5<salvlog.thresh, id])
  dist_salvlogonly1 <- c(site_exprepl(disttab[distv*1.5>=salvlog.thresh, id]))
  dist_salvlogonly<- dist_salvlogonly1[!dist_salvlogonly1%in%sites_harvprio]
  dist_extmgmtreact<- sites_harvprio
}else{
  #dist_nosalv<- c(av_gf[vkilled_tot>0 & vkilled_tot<salvlog.thresh, unique(id)], av_ps[V_killedstorm>0 & V_killedstorm<=salvlog.thresh, unique(id)])
  dist_nosalv <- site_exprepl(disttab[distv>0 & distv<salvlog.thresh, id])
  dist_salvlogonly1 <- c(site_exprepl(disttab[distv>=salvlog.thresh, id]))
  dist_salvlogonly<- dist_salvlogonly1[!dist_salvlogonly1%in%sites_harvprio]
  dist_extmgmtreact<- sites_harvprio
}
length(dist_nosalv)
length(dist_salvlogonly)
length(dist_extmgmtreact)





# expand for replicates
# all<- c(sapply(all, site_exprepl))
# dist_0<- c(sapply(dist_0, site_exprepl))
# dist_all<- c(sapply(dist_all, site_exprepl))
# dist_low<- c(sapply(dist_low, site_exprepl))
# dist_high<- c(sapply(dist_high, site_exprepl))

# dist20plus<- c(av_gf[vkilled_tot>20, unique(id)], av_ps[V_killedstorm>20, unique(id)])


load("data/thinmat_dists_v0.4_psgf_rgrfact0.5.Rdata") #thinmat_dists_v0.3_psgf // version with regrowth!!


regrsites<- as.vector(which(thinmat_dists_v0.4_psgf[,7,"ba"]>0))
#mout[regrsites]
thinmat_dists_v0.4_psgf[,7,"ba"]>0
thinmat_dists_v0.4_psgf[regrsites,7,]
regrlayers<- as.vector(thinmat_dists_v0.4_psgf[regrsites,7,3])

regrsites_l4 <- regrsites[which(regrlayers==4)]
regrsites_l1x <- 0

regrsites_l4<- c(sapply(regrsites_l4, site_exprepl)) # replication expansion


### there still seem to be some layers in the rgrow set that aren't actually initiated by te disturbance, but have been growing before. distorts the regrowth, especially if mature regrowth-labelled sites are harvested
# library(data.table)
# av_gf[id%in%regrsites_l4 & layer==4, ba]
# av_gf[id%in%regrsites_l4 & layer==4, dbh]
# av_ps[id%in%regrsites_l4 & layer==4, ba]
# av_ps[id%in%regrsites_l4 & layer==4, dbh]
# 
# av_ps[id%in%regrsites_l1 & layer==1, ba]
# av_gf[id%in%regrsites_l1 & layer==1, ba]
# 
# sum(moutxx[regrsites_l4, 3, "V", 4, 1])
# sum(moutxx[regrsites_l4, 2, "V", 4, 1])
# sum(moutxx[regrsites_l4, 12, "V", 4, 1])
# plot(apply(moutxx[regrsites_l4, , "V", 4, 1], 2, sum)/length(regrsites_l4))
# 
# round(moutxx[regrsites_l4, 20, "V", 4, 1])
# max(moutxx[regrsites_l4, 20, "V", 4, 1])
# 
# which(moutxx[regrsites_l4, 20, "V", 4, 1]==max(moutxx[regrsites_l4, 20, "V", 4, 1]))
# 
# moutxx[regrsites_l4[321],,"V",4,1]
# 
# moutxx[regrsites_l4[321],,"siteID",4,1]
# 
# av_ps[id==808,]
# 
# 
# moutxx[808,3,"V",,1]
# moutxx[808,2,"V",,1]
# 
# sum(mout_nod[regrsites_l4,22, "V", 4, 1])
# 
# sum(moutxx[regrsites_l4,22, "V", 4, 1])
# sum(mout_nod[regrsites_l1,22, "V", 1, 1])
# 
# sum(moutxx[regrsites_l1,22, "V", 1, 1])

# 
# table(thinmat_dists_v0.4_psgf[regrsites_l4, 7,3])
# 
# thinmat_dists_v0.4_psgf[regrsites_l4, 7,]
# 
# mout[regrsites_l4,1,"N",4,1]
# mout[regrsites_l4,3,"N",4,1]
# 


av_gf[, vkilled_tot:=max(vkilled_tot), by=id] # gapfilling: sometimes double-accounting of undisturbed side cohorts with disturbed main cohorts as undisturbed, fix



subsets <- c("all", "dist_0", "dist_all", "dist_nosalv", "dist_salvlogonly", "dist_extmgmtreact")
#
# length(all)
# length(dist_0)
# length(dist_all)
# length(dist_nosalv)
# length(dist_salvlogonly)
# length(dist_extmgmtreact)
# 385/7
# 
# length(all)
# length(dist_0)+
# length(dist_nosalv)+
# length(dist_salvlogonly)+
# length(dist_extmgmtreact)
# 
# 
# 
# 
# 18312/7
# 


# sublist <- list(all=all, dist0, dist_all, dist5, dist10, dist20, dist20plus)
# sublist[all]
# 
# str(sublist)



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
  #  runx<- 1
  
  runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
  load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
  mout <- moutxx
  
  ##### SCENARIO 1
  
  sumdt[scen==scen1name & run==runx & subset=="all", v:=apply(mout[all,,"V",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen1name & run==runx & subset=="all", vrem:=apply(mout[all,,"VroundWood",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen1name & run==runx & subset=="all", deadw:=apply(mout[all,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen1name & run==runx & subset=="all", grossgrowth:=apply(mout[all,,"grossGrowth",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen1name & run==runx & subset=="all", cstock_standing:=apply(mout[all,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(all)/1000]
  sumdt[scen==scen1name & run==runx & subset=="all", cstock_tot:=cstock_standing+deadw*wd/1000] 
  #regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%all)]
  
  regrsites_l1x <- 0
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%all)]
  sumdt[scen==scen1name & run==runx & subset=="all", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(all)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(all)]
  
  
  
  
  
  
  # sumdt[scen==scen1name & run==runx & subset=="all", v]
  # sumdt[scen==scen1name & run==runx & subset=="all", ]
  # sumdt[scen==scen1name & run==runx & subset=="all", cstock_standing]
  # sumdt[scen==scen1name & run==runx & subset=="all" & year<2003, cstock_standing]
  # sumdt[scen==scen1name & run==runx & subset=="all" & year<2003, cstock_tot]
  # points(sumdt[scen==scen1name & run==runx & subset=="all", cstock_tot], col="red", pch=2)
  # 
  # 
  
  
  ####
  sumdt[scen==scen1name & run==runx & subset=="dist_0", v:=apply(mout[dist_0,,"V",,1], 2, sum, na.rm=T)/length(dist_0)]
  sumdt[scen==scen1name & run==runx & subset=="dist_0", vrem:=apply(mout[dist_0,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_0)]
  sumdt[scen==scen1name & run==runx & subset=="dist_0", deadw:=apply(mout[dist_0,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_0)]
  sumdt[scen==scen1name & run==runx & subset=="dist_0", grossgrowth:=apply(mout[dist_0,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_0)]
  sumdt[scen==scen1name & run==runx & subset=="dist_0", cstock_standing:=apply(mout[dist_0,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_0)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist_0", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%dist_0)]
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_0)]
  sumdt[scen==scen1name & run==runx & subset=="dist_0", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(dist_0)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_0)]
  
  
  sumdt[scen==scen1name & run==runx & subset=="dist_all", v:=apply(mout[dist_all,,"V",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", vrem:=apply(mout[dist_all,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", deadw:=apply(mout[dist_all,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", grossgrowth:=apply(mout[dist_all,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", cstock_standing:=apply(mout[dist_all,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_all)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%dist_all)]
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_all)]
  sumdt[scen==scen1name & run==runx & subset=="dist_all", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(dist_all)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_all)]
  
  # sumdt[scen==scen1name & run==runx & subset=="dist5", v:=apply(mout[dist5,,"V",,1], 2, sum, na.rm=T)/length(dist5)]
  # sumdt[scen==scen1name & run==runx & subset=="dist5", vrem:=apply(mout[dist5,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist5)]
  # sumdt[scen==scen1name & run==runx & subset=="dist5", deadw:=apply(mout[dist5,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist5)]
  # sumdt[scen==scen1name & run==runx & subset=="dist5", grossgrowth:=apply(mout[dist5,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist5)]
  # sumdt[scen==scen1name & run==runx & subset=="dist5", cstock_standing:=apply(mout[dist5,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist5)/1000]
  # sumdt[scen==scen1name & run==runx & subset=="dist5", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # # regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%dist5)]
  # regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist5)]
  # sumdt[scen==scen1name & run==runx & subset=="dist5", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(dist5)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist5)]
  # 
  # sumdt[scen==scen1name & run==runx & subset=="dist_low", v:=apply(mout[dist_low,,"V",,1], 2, sum, na.rm=T)/length(dist_low)]
  # sumdt[scen==scen1name & run==runx & subset=="dist_low", vrem:=apply(mout[dist_low,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_low)]
  # sumdt[scen==scen1name & run==runx & subset=="dist_low", deadw:=apply(mout[dist_low,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_low)]
  # sumdt[scen==scen1name & run==runx & subset=="dist_low", grossgrowth:=apply(mout[dist_low,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_low)]
  # sumdt[scen==scen1name & run==runx & subset=="dist_low", cstock_standing:=apply(mout[dist_low,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_low)/1000]
  # sumdt[scen==scen1name & run==runx & subset=="dist_low", cstock_tot:=cstock_standing+deadw*wd/1000]
  # #regrsites_l1x <- which(regrsites_l1%in%dist_low) # just one site, messes up apply() below, which needs a data frame and not a vector. do that site manually
  # regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_low)]  
  # sumdt[scen==scen1name & run==runx & subset=="dist_low", vregrowth:=apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_low)]
  # 
  # 
  
  sumdt[scen==scen1name & run==runx & subset=="dist_nosalv", v:=apply(mout[dist_nosalv,,"V",,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  sumdt[scen==scen1name & run==runx & subset=="dist_nosalv", vrem:=apply(mout[dist_nosalv,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  sumdt[scen==scen1name & run==runx & subset=="dist_nosalv", deadw:=apply(mout[dist_nosalv,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  sumdt[scen==scen1name & run==runx & subset=="dist_nosalv", grossgrowth:=apply(mout[dist_nosalv,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  sumdt[scen==scen1name & run==runx & subset=="dist_nosalv", cstock_standing:=apply(mout[dist_nosalv,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_nosalv)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist_nosalv", cstock_tot:=cstock_standing+deadw*wd/1000]
  #regrsites_l1x <- which(regrsites_l1%in%dist_nosalv) # just one site, messes up apply() below, which needs a data frame and not a vector. do that site manually
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_nosalv)]  
  sumdt[scen==scen1name & run==runx & subset=="dist_nosalv", vregrowth:=apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  
  
  
  sumdt[scen==scen1name & run==runx & subset=="dist_salvlogonly", v:=apply(mout[dist_salvlogonly,,"V",,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  sumdt[scen==scen1name & run==runx & subset=="dist_salvlogonly", vrem:=apply(mout[dist_salvlogonly,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  sumdt[scen==scen1name & run==runx & subset=="dist_salvlogonly", deadw:=apply(mout[dist_salvlogonly,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  sumdt[scen==scen1name & run==runx & subset=="dist_salvlogonly", grossgrowth:=apply(mout[dist_salvlogonly,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  sumdt[scen==scen1name & run==runx & subset=="dist_salvlogonly", cstock_standing:=apply(mout[dist_salvlogonly,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_salvlogonly)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist_salvlogonly", cstock_tot:=cstock_standing+deadw*wd/1000]
  #regrsites_l1x <- which(regrsites_l1%in%dist_salvlogonly) # just one site, messes up apply() below, which needs a data frame and not a vector. do that site manually
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_salvlogonly)]  
  sumdt[scen==scen1name & run==runx & subset=="dist_salvlogonly", vregrowth:=apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  
  
  sumdt[scen==scen1name & run==runx & subset=="dist_extmgmtreact", v:=apply(mout[dist_extmgmtreact,,"V",,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  sumdt[scen==scen1name & run==runx & subset=="dist_extmgmtreact", vrem:=apply(mout[dist_extmgmtreact,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  sumdt[scen==scen1name & run==runx & subset=="dist_extmgmtreact", deadw:=apply(mout[dist_extmgmtreact,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  sumdt[scen==scen1name & run==runx & subset=="dist_extmgmtreact", grossgrowth:=apply(mout[dist_extmgmtreact,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  sumdt[scen==scen1name & run==runx & subset=="dist_extmgmtreact", cstock_standing:=apply(mout[dist_extmgmtreact,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)/1000]
  sumdt[scen==scen1name & run==runx & subset=="dist_extmgmtreact", cstock_tot:=cstock_standing+deadw*wd/1000]
  #regrsites_l1x <- which(regrsites_l1%in%dist_extmgmtreact) # just one site, messes up apply() below, which needs a data frame and not a vector. do that site manually
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_extmgmtreact)]  
  sumdt[scen==scen1name & run==runx & subset=="dist_extmgmtreact", vregrowth:=apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  
  
  
  #### REGROWTH CHECKING
  
  #   regrsites_l4[]
  #   thinmat_dists_v0.3_psgf[2399, ,]
  #   
  #   thinmat_dists_v0.4_psgf[regrsites_l4x, 7,]
  #   thinmat_dists_v0.4_psgf[2399,,]
  # thinmat_dists_v0.4_psgf[c(300, 301, 302, 303, 304, 305, 306, 307, 308, 309, 310),7,]
  #   mout[c(300, 301, 302, 303, 304, 305, 306, 307, 308, 309, 310), 4, "BA",  4, 1]
  # #   
  #   
  #   mout[regrsites_l4, 1, "V", 4, 1]
  #   mout[regrsites_l4, 3, "V", 4, 1]
  #   
  #  #  
  #  #  
  #  #    range(mout[regrsites_l4, 3, "V", 4, 1])
  #  #  hist(mout[regrsites_l4, 3, "V", 4, 1])
  #  # hist(mout[regrsites_l4, 3, "N", 4, 1], breaks = 100)
  #  #  
  #  #  
  #  #  
  #   
  #   plot(mout[300, 1:20, "BA",  4, 1])
  #   plot(mout[301, 1:20, "BA",  4, 1])
  #   plot(mout[303, 1:20, "BA",  4, 1])
  #   plot(mout[304, 1:20, "BA",  4, 1])
  #   
  #   
  #   
  #   av_ps[id%in%regrsites_l4x, V_killedstorm ]
  #   
  #   mout[regrsites_l4x, 4, "BA",  4, 1]
  #   # mout[regrsites_l4x,1:10,"V",4,1]
  #   # 
  #   # mout[33,1:50,"V",4,1]
  #   # 
  #   # 
  #  //REGROWTHCHECKING ####
  
  
  
  runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
  load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
  mout <- moutxx
  
  ##### SCENARIO 2
  
  sumdt[scen==scen2name & run==runx & subset=="all", v:=apply(mout[all,,"V",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen2name & run==runx & subset=="all", vrem:=apply(mout[all,,"VroundWood",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen2name & run==runx & subset=="all", deadw:=apply(mout[all,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen2name & run==runx & subset=="all", grossgrowth:=apply(mout[all,,"grossGrowth",,1], 2, sum, na.rm=T)/length(all)]
  sumdt[scen==scen2name & run==runx & subset=="all", cstock_standing:=apply(mout[all,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(all)/1000]
  sumdt[scen==scen2name & run==runx & subset=="all", cstock_tot:=cstock_standing+deadw*wd/1000] 
  #regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%all)]
  
  regrsites_l1x <- 0
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%all)]
  sumdt[scen==scen2name & run==runx & subset=="all", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(all)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(all)]
  
  
  
  
  
  
  # sumdt[scen==scen2name & run==runx & subset=="all", v]
  # sumdt[scen==scen2name & run==runx & subset=="all", ]
  # sumdt[scen==scen2name & run==runx & subset=="all", cstock_standing]
  # sumdt[scen==scen2name & run==runx & subset=="all" & year<2003, cstock_standing]
  # sumdt[scen==scen2name & run==runx & subset=="all" & year<2003, cstock_tot]
  # points(sumdt[scen==scen2name & run==runx & subset=="all", cstock_tot], col="red", pch=2)
  # 
  # 
  
  
  ####
  sumdt[scen==scen2name & run==runx & subset=="dist_0", v:=apply(mout[dist_0,,"V",,1], 2, sum, na.rm=T)/length(dist_0)]
  sumdt[scen==scen2name & run==runx & subset=="dist_0", vrem:=apply(mout[dist_0,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_0)]
  sumdt[scen==scen2name & run==runx & subset=="dist_0", deadw:=apply(mout[dist_0,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_0)]
  sumdt[scen==scen2name & run==runx & subset=="dist_0", grossgrowth:=apply(mout[dist_0,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_0)]
  sumdt[scen==scen2name & run==runx & subset=="dist_0", cstock_standing:=apply(mout[dist_0,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_0)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist_0", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%dist_0)]
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_0)]
  sumdt[scen==scen2name & run==runx & subset=="dist_0", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(dist_0)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_0)]
  
  
  sumdt[scen==scen2name & run==runx & subset=="dist_all", v:=apply(mout[dist_all,,"V",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", vrem:=apply(mout[dist_all,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", deadw:=apply(mout[dist_all,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", grossgrowth:=apply(mout[dist_all,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", cstock_standing:=apply(mout[dist_all,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_all)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%dist_all)]
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_all)]
  sumdt[scen==scen2name & run==runx & subset=="dist_all", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(dist_all)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_all)]
  
  # sumdt[scen==scen2name & run==runx & subset=="dist5", v:=apply(mout[dist5,,"V",,1], 2, sum, na.rm=T)/length(dist5)]
  # sumdt[scen==scen2name & run==runx & subset=="dist5", vrem:=apply(mout[dist5,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist5)]
  # sumdt[scen==scen2name & run==runx & subset=="dist5", deadw:=apply(mout[dist5,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist5)]
  # sumdt[scen==scen2name & run==runx & subset=="dist5", grossgrowth:=apply(mout[dist5,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist5)]
  # sumdt[scen==scen2name & run==runx & subset=="dist5", cstock_standing:=apply(mout[dist5,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist5)/1000]
  # sumdt[scen==scen2name & run==runx & subset=="dist5", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # # regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%dist5)]
  # regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist5)]
  # sumdt[scen==scen2name & run==runx & subset=="dist5", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(dist5)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist5)]
  # 
  # sumdt[scen==scen2name & run==runx & subset=="dist_low", v:=apply(mout[dist_low,,"V",,1], 2, sum, na.rm=T)/length(dist_low)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_low", vrem:=apply(mout[dist_low,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_low)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_low", deadw:=apply(mout[dist_low,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_low)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_low", grossgrowth:=apply(mout[dist_low,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_low)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_low", cstock_standing:=apply(mout[dist_low,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_low)/1000]
  # sumdt[scen==scen2name & run==runx & subset=="dist_low", cstock_tot:=cstock_standing+deadw*wd/1000]
  # #regrsites_l1x <- which(regrsites_l1%in%dist_low) # just one site, messes up apply() below, which needs a data frame and not a vector. do that site manually
  # regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_low)]  
  # sumdt[scen==scen2name & run==runx & subset=="dist_low", vregrowth:=apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_low)]
  # 
  # 
  
  sumdt[scen==scen2name & run==runx & subset=="dist_nosalv", v:=apply(mout[dist_nosalv,,"V",,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  sumdt[scen==scen2name & run==runx & subset=="dist_nosalv", vrem:=apply(mout[dist_nosalv,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  sumdt[scen==scen2name & run==runx & subset=="dist_nosalv", deadw:=apply(mout[dist_nosalv,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  sumdt[scen==scen2name & run==runx & subset=="dist_nosalv", grossgrowth:=apply(mout[dist_nosalv,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  sumdt[scen==scen2name & run==runx & subset=="dist_nosalv", cstock_standing:=apply(mout[dist_nosalv,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_nosalv)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist_nosalv", cstock_tot:=cstock_standing+deadw*wd/1000]
  #regrsites_l1x <- which(regrsites_l1%in%dist_nosalv) # just one site, messes up apply() below, which needs a data frame and not a vector. do that site manually
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_nosalv)]  
  sumdt[scen==scen2name & run==runx & subset=="dist_nosalv", vregrowth:=apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_nosalv)]
  
  
  
  sumdt[scen==scen2name & run==runx & subset=="dist_salvlogonly", v:=apply(mout[dist_salvlogonly,,"V",,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  sumdt[scen==scen2name & run==runx & subset=="dist_salvlogonly", vrem:=apply(mout[dist_salvlogonly,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  sumdt[scen==scen2name & run==runx & subset=="dist_salvlogonly", deadw:=apply(mout[dist_salvlogonly,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  sumdt[scen==scen2name & run==runx & subset=="dist_salvlogonly", grossgrowth:=apply(mout[dist_salvlogonly,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  sumdt[scen==scen2name & run==runx & subset=="dist_salvlogonly", cstock_standing:=apply(mout[dist_salvlogonly,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_salvlogonly)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist_salvlogonly", cstock_tot:=cstock_standing+deadw*wd/1000]
  #regrsites_l1x <- which(regrsites_l1%in%dist_salvlogonly) # just one site, messes up apply() below, which needs a data frame and not a vector. do that site manually
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_salvlogonly)]  
  sumdt[scen==scen2name & run==runx & subset=="dist_salvlogonly", vregrowth:=apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_salvlogonly)]
  
  
  sumdt[scen==scen2name & run==runx & subset=="dist_extmgmtreact", v:=apply(mout[dist_extmgmtreact,,"V",,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  sumdt[scen==scen2name & run==runx & subset=="dist_extmgmtreact", vrem:=apply(mout[dist_extmgmtreact,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  sumdt[scen==scen2name & run==runx & subset=="dist_extmgmtreact", deadw:=apply(mout[dist_extmgmtreact,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  sumdt[scen==scen2name & run==runx & subset=="dist_extmgmtreact", grossgrowth:=apply(mout[dist_extmgmtreact,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  sumdt[scen==scen2name & run==runx & subset=="dist_extmgmtreact", cstock_standing:=apply(mout[dist_extmgmtreact,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)/1000]
  sumdt[scen==scen2name & run==runx & subset=="dist_extmgmtreact", cstock_tot:=cstock_standing+deadw*wd/1000]
  #regrsites_l1x <- which(regrsites_l1%in%dist_extmgmtreact) # just one site, messes up apply() below, which needs a data frame and not a vector. do that site manually
  regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_extmgmtreact)]  
  sumdt[scen==scen2name & run==runx & subset=="dist_extmgmtreact", vregrowth:=apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_extmgmtreact)]
  
  # 
  # sumdt[scen==scen2name & run==runx & subset=="dist_high", v:=apply(mout[dist_high,,"V",,1], 2, sum, na.rm=T)/length(dist_high)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_high", vrem:=apply(mout[dist_high,,"VroundWood",,1], 2, sum, na.rm=T)/length(dist_high)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_high", deadw:=apply(mout[dist_high,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/length(dist_high)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_high", grossgrowth:=apply(mout[dist_high,,"grossGrowth",,1], 2, sum, na.rm=T)/length(dist_high)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_high", cstock_standing:=apply(mout[dist_high,,c("Wbranch", "WfineRoots", "Wstem", "wf_STKG", "W_croot", "Wdb"),,1], 2, sum, na.rm=T)/length(dist_high)/1000]
  # sumdt[scen==scen2name & run==runx & subset=="dist_high", cstock_tot:=cstock_standing+deadw*wd/1000] 
  # # regrsites_l1x <- regrsites_l4[which(regrsites_l1%in%dist_high)]
  # regrsites_l4x <- regrsites_l4[which(regrsites_l4%in%dist_high)]
  # sumdt[scen==scen2name & run==runx & subset=="dist_high", vregrowth:=apply(mout[regrsites_l1x,,"V",1,1], 2, sum, na.rm=T)/length(dist_high)+apply(mout[regrsites_l4x,,"V",4,1], 2, sum, na.rm=T)/length(dist_high)]
  # 
  # 
  print(paste("Sums for run", runx, "completed."))
}
sumdt
#sumdt[run==1 & scen=="dist" & subset=="dist_low",]
# 
# 
# sumdt[year==2050 & scen=="dist" & subset=="all", ]
# # 
# # 
# # 
#  sumdt[year==1999 & scen=="dist" & subset=="dist10" & run==1, vregrowth]
# sumdt[year==2010 & scen=="dist" & subset=="dist0" & run==2, vregrowth]
# sumdt[year==2010 & scen=="dist" & subset=="dist0", vregrowth]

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
    #diffdt[run==runx & subset==paste0(subsetx), v]
    # diffdt[run==runx & subset==paste0(subsetx),]
    diffdt[run==runx & subset==paste0(subsetx), v:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), v]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), v]]
    diffdt[run==runx & subset==paste0(subsetx), vrem:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), vrem]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), vrem]]
    diffdt[run==runx & subset==paste0(subsetx), deadw:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), deadw]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), deadw]]
    diffdt[run==runx & subset==paste0(subsetx), grossgrowth:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), grossgrowth]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), grossgrowth]]
    diffdt[run==runx & subset==paste0(subsetx), cstock_standing:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), cstock_standing]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), cstock_standing]]
    diffdt[run==runx & subset==paste0(subsetx), cstock_tot:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), cstock_tot]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), cstock_tot]]  
    diffdt[run==runx & subset==paste0(subsetx), vregrowth:=sumdt[scen==paste(scen1name) & run==runx  & subset==paste0(subsetx), vregrowth]-sumdt[scen==paste(scen2name) & run==runx  & subset==paste0(subsetx), vregrowth]]
  }
}


diffdt
diffdt[run==runx & subset==paste0(subsetx), ]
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
#diffdtx[, mean(v), by=year]



#### PLOTTING DIFFERENCE BTW DIST/NODIST RUNS ####
for(subsetx in subsets){
  #subsetx="all"
  diffdtx <- diffdt[subset==paste(subsetx), ]
  nx <-  length(eval(parse(text =subsetx)))
  ##
  # subsetx = "dist_all"
  # length(eval(parse(text =subsetx)))
  ##
  eval(parse(text =subsetx))
  p_dv<- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=v, col=as.factor(run)), alpha=0.5)+
    #geom_smooth(data=diffdtx[year>1999], aes(x=year, y=v), col="red")+ 
    geom_line(data=diffdtx[, mean(v), by=year], aes(x=year, y=V1), col="darkgreen", size=1)+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean volume (m3/ha)")
  
  p_dvrem<- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=vrem, col=as.factor(run)), alpha=0.5)+
    #geom_smooth(data=diffdtx[year>2000], aes(x=year, y=vrem), col="darkgreen")+ 
    geom_line(data=diffdtx[, mean(vrem), by=year], aes(x=year, y=V1), col="darkgreen", size=1)+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean harvested roundwood volume (m3/ha/a)")+
  #geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3)))
  # annotate("label", x = 2070, y = 0.8*max(diffdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3))) 
  
  p_ddw <- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=deadw, col=as.factor(run)), alpha=0.5)+
    #geom_smooth(data=diffdtx[year>1999], aes(x=year, y=deadw), col="darkgreen")+ 
    geom_line(data=diffdtx[, mean(deadw), by=year], aes(x=year, y=V1), col="darkgreen", size=1)+ 
    
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean deadwood volume (m3/ha)")
  
  p_dgg <- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=grossgrowth, col=as.factor(run)), alpha=0.5)+
    #geom_smooth(data=diffdtx[year>1999], aes(x=year, y=grossgrowth), col="darkgreen")+ 
    geom_line(data=diffdtx[, mean(grossgrowth), by=year], aes(x=year, y=V1), col="darkgreen", size=1)+ 
    
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean gross growth (m3/ha/a)")
  
  p_dctot<- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=cstock_tot, col=as.factor(run)), alpha=0.5)+
    #geom_smooth(data=diffdtx[year>1999], aes(x=year, y=cstock_tot), col="darkgreen")+ 
    geom_line(data=diffdtx[, mean(cstock_tot), by=year], aes(x=year, y=V1), col="darkgreen", size=1)+ 
    
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean C stock (t/ha)")
  
  p_dregr<- ggplot()+
    geom_line(data=diffdtx, aes(x=year, y=vregrowth, col=as.factor(run)), alpha=0.5)+
    #geom_smooth(data=diffdtx[year>1999], aes(x=year, y=vregrowth), col="darkgreen")+ 
    geom_line(data=diffdtx[, mean(vregrowth), by=year], aes(x=year, y=V1), col="darkgreen", size=1)+ 
    
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ylim(-2,2)+
  #ggtitle("mean V of disturbance-induced regrowth")
  
  save(p_dv, p_dvrem, p_dregr, p_ddw, p_dctot, p_dgg, diffdt, sumdt, file=paste0("plots/plotobjs_", addinf1, "_", subsetx, ".Rdata"))
  
  
  
  
  p_dall<- ggarrange(p_dv, p_dvrem, p_dregr, p_ddw, p_dctot, p_dgg, nrow=2, ncol=3, common.legend = T, legend="bottom")
  p_dall<- annotate_figure(p_dall, top =paste0("Difference between scenarios \nbaseline: ", scen2name, ", deviating scenario: ", scen1name))
  p_dall<- annotate_figure(p_dall, top =text_grob(paste0(subsetx, " \n[N=", nx, "/", round(nx/(2616*nrepl)*100, 1), "%]"), color = "darkred", size = 14))
  
  
  
  
  ggsave(p_dall, file=paste0("plots/scendiff_nod.v.d_", subsetx, addinf1,addinfx,".pdf"), width=16, height=9)
  
}

#### PLOTTING ABSOLUTE VALUES (DIST SCENARIO) ####

for(subsetx in subsets){
  #subsetx="all"
  sumdtx <- sumdt[subset==paste(subsetx) & scen=="dist", ]
  nx <-  length(eval(parse(text =subsetx)))
  ##
  # subsetx = "dist_all"
  # length(eval(parse(text =subsetx)))
  ##
  #  eval(parse(text =subsetx))
  p_v<- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=v, col=as.factor(run)), alpha=0.5)+
    #   geom_smooth(data=sumdtx[year>1999], aes(x=year, y=v), col="red")+ 
    #   geom_line(data=sumdtx[, mean(v), by=year], aes(x=year, y=V1), col="magenta", size=2)+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean volume (m3/ha)")
  
  p_vrem<- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=vrem, col=as.factor(run)), alpha=0.5)+
    #  geom_smooth(data=sumdtx[year>2000], aes(x=year, y=vrem), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean harvested roundwood volume (m3/ha/a)")+
  #geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(sumdtx[year>2000, mean(vrem)],3)))
  # annotate("label", x = 2070, y = 0.8*max(sumdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(sumdtx[year>2000, mean(vrem)],3))) 
  
  p_dw <- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=deadw, col=as.factor(run)), alpha=0.5)+
    #  geom_smooth(data=sumdtx[year>1999], aes(x=year, y=deadw), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean deadwood volume (m3/ha)")
  
  p_gg <- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=grossgrowth, col=as.factor(run)), alpha=0.5)+
    # geom_smooth(data=sumdtx[year>1999], aes(x=year, y=grossgrowth), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean gross growth (m3/ha/a)")
  
  p_ctot<- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=cstock_tot, col=as.factor(run)), alpha=0.5)+
    # geom_smooth(data=sumdtx[year>1999], aes(x=year, y=cstock_tot), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean C stock (t/ha)")
  
  p_regr<- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=vregrowth, col=as.factor(run)), alpha=0.5)+
    # geom_smooth(data=sumdtx[year>1999], aes(x=year, y=vregrowth), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ylim(-2,2)+
  #ggtitle("mean V of disturbance-induced regrowth")
  
  save(p_v, p_vrem, p_regr, p_dw, p_ctot, p_gg, sumdt, file=paste0("plots/plotobjs_absolute_", addinf1, "_", subsetx, ".Rdata"))
  
  
  
  p_all<- ggarrange(p_v, p_vrem, p_regr, p_dw, p_ctot, p_gg, nrow=2, ncol=3, common.legend = T, legend="bottom")
  p_all<- annotate_figure(p_all, top =paste0("Absolute values, disturbed run"))
  p_all<- annotate_figure(p_all, top =text_grob(paste0(subsetx, " \n[N=", nx, "/", round(nx/(2616*nrepl)*100, 1), "%]"), color = "darkred", size = 14))
  
  
  
  
  ggsave(p_all, file=paste0("plots/dist_abs_", subsetx, addinf1,addinfx,".pdf"), width=16, height=9)
  
}

#### #### PLOTTING ABSOLUTE VALUES (NODIST SCENARIO) ####

for(subsetx in subsets){
  #subsetx="all"
  sumdtx <- sumdt[subset==paste(subsetx) & scen=="nodist", ]
  nx <-  length(eval(parse(text =subsetx)))
  ##
  # subsetx = "dist_all"
  # length(eval(parse(text =subsetx)))
  ##
  #  eval(parse(text =subsetx))
  p_v<- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=v, col=as.factor(run)), alpha=0.5)+
    #   geom_smooth(data=sumdtx[year>1999], aes(x=year, y=v), col="red")+ 
    #   geom_line(data=sumdtx[, mean(v), by=year], aes(x=year, y=V1), col="magenta", size=2)+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean volume (m3/ha)")
  
  p_vrem<- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=vrem, col=as.factor(run)), alpha=0.5)+
    #  geom_smooth(data=sumdtx[year>2000], aes(x=year, y=vrem), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean harvested roundwood volume (m3/ha/a)")+
  #geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(sumdtx[year>2000, mean(vrem)],3)))
  # annotate("label", x = 2070, y = 0.8*max(sumdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(sumdtx[year>2000, mean(vrem)],3))) 
  
  p_dw <- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=deadw, col=as.factor(run)), alpha=0.5)+
    #  geom_smooth(data=sumdtx[year>1999], aes(x=year, y=deadw), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean deadwood volume (m3/ha)")
  
  p_gg <- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=grossgrowth, col=as.factor(run)), alpha=0.5)+
    # geom_smooth(data=sumdtx[year>1999], aes(x=year, y=grossgrowth), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean gross growth (m3/ha/a)")
  
  p_ctot<- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=cstock_tot, col=as.factor(run)), alpha=0.5)+
    # geom_smooth(data=sumdtx[year>1999], aes(x=year, y=cstock_tot), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ggtitle("mean C stock (t/ha)")
  
  p_regr<- ggplot()+
    geom_line(data=sumdtx, aes(x=year, y=vregrowth, col=as.factor(run)), alpha=0.5)+
    # geom_smooth(data=sumdtx[year>1999], aes(x=year, y=vregrowth), col="darkgreen")+ 
    geom_hline(yintercept=0, col="red", lty=2)#+
  #ylim(-2,2)+
  #ggtitle("mean V of disturbance-induced regrowth")
  
  save(p_v, p_vrem, p_regr, p_dw, p_ctot, p_gg, sumdt, file=paste0("plots/plotobjs_absolute_", addinf1, "_", subsetx, ".Rdata"))
  
  
  
  p_all<- ggarrange(p_v, p_vrem, p_regr, p_dw, p_ctot, p_gg, nrow=2, ncol=3, common.legend = T, legend="bottom")
  p_all<- annotate_figure(p_all, top =paste0("Absolute values, undisturbed run"))
  p_all<- annotate_figure(p_all, top =text_grob(paste0(subsetx, " \n[N=", nx, "/", round(nx/(2616*nrepl)*100, 1), "%]"), color = "darkred", size = 14))
  
  
  
  
  ggsave(p_all, file=paste0("plots/nodist_abs_", subsetx, addinf1,addinfx,".pdf"), width=16, height=9)
  
}


library(qpdf)
plotfiles <- list()
for(subsetx in subsets){
  plotfiles <- append(plotfiles, paste0("plots/scendiff_nod.v.d_", subsetx, addinf1, addinfx, ".pdf"))
}
subsetx <- "ALL"
pdf_combine(plotfiles, paste0("plots/scendiff_nod.v.d_", subsetx, addinf1,addinfx,".pdf"))



plotfiles <- list()
for(subsetx in subsets){
  plotfiles <- append(plotfiles, paste0("plots/dist_abs_", subsetx, addinf1, addinfx, ".pdf"))
}
subsetx <- "ALL"
pdf_combine(plotfiles, paste0("plots/dist_abs_", subsetx, addinf1,addinfx,".pdf"))


plotfiles <- list()
for(subsetx in subsets){
  plotfiles <- append(plotfiles, paste0("plots/nodist_abs_", subsetx, addinf1, addinfx, ".pdf"))
}
subsetx <- "ALL"
pdf_combine(plotfiles, paste0("plots/nodist_abs_", subsetx, addinf1,addinfx,".pdf"))


