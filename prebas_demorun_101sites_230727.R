# demo run
#sites 200:300, includes 5 sites with damaged vol >20m3

.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
# library(devtools)
# vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
# install_github("ForModLabUHel/Rprebasso", ref=vPREBAS, force = TRUE)

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)

?InitMultiSite
source("r/functions.R")

load("data/siteInfo_ps.gapf_v0.1.Rdata") #siteInfoX
load("data/thinningmat_toinit_v0.1.Rdata")# thinmat
load("data/multiInitVar_gapf.ps_v0.1.Rdata")# multiInitVarX
load("data/harvlims_v0.1.Rdata") #harvlim_...
load("data/plotareas_v0.1.rData") #areasx
#load("data/thinmat_dists_v0.2.Rdata")# thinmat_dists_v0.2 !!! v0.2: reodered thinnum by layer ### ATTENTION; PS ONLY!!! 
load("data/thinmat_dists_v0.3_psgf.Rdata") #thinmat_dists_v0.3_psgf
#load("data/prebruns_devclass3init_v0.1.Rdata") # for checking init values
#mout_all[age<15 & age>9 & sitetype==3 & species==2,]

av_gf<- fread("data/prebin_addvars_gapf_v0.1.csv")
av_ps<- fread("data/prebin_addvars_ps_v0.1.csv")
# transect weather data (provided manually by francesco)
load("data/weatherTran.rda")
# extract/convert climate data
# values from transect weather data
# there: 20 years *365d, for all 7 transect sites
# for now: identical weather data from site 2
# -> one climID


#### WEATHER DATA ####
transectno <- 2

par_20y_1s <- PARtran[transectno,]
par <- matrix(rep(par_20y_1s, 5), 1, 365*100)
tair_20y_1s <- TAirtran[transectno,]
tair <- matrix(rep(tair_20y_1s, 5), 1, 365*100)
precip_20y_1s <- Preciptran[transectno,]
precip <- matrix(rep(precip_20y_1s, 5), 1, 365*100)
vpd_20y_1s <- VPDtran[transectno,]
vpd <- matrix(rep(vpd_20y_1s, 5), 1, 365*100)
co2_20y_1s <- CO2tran[transectno,]
co2 <- matrix(rep(co2_20y_1s, 5), 1, 365*100)

#### SIMPLE ADD INFO ####
nSites <- nrow(siteInfoX)
maxNlayers <- 6
nYears <- 100

#### CHANGING PHARVTREES #### 
# pharvtrees: ratio of windthrown trees that are collected
# 0 = all left in stand, 1=all collected/harvested
# note: no salvage logging besides directly damaged trees whatsoever
pharvtrees <- 0
thinmat_pharvtest<- thinmat_dists_v0.3_psgf
distthin<- which(thinmat_pharvtest[,,"pHarvTrees"]==1)
thinmat_pharvtest[,,"pHarvTrees"][distthin] <- pharvtrees
thinmat_dists_v0.3_psgf[,,"pHarvTrees"]

#### INITIALISE PREBAS
initPrebas_demo=InitMultiSite(nYearsMS = rep(nYears, 101), 
                         #initPrebas=initmultisite2(nYearsMS = rep(nYears, nSites), 
                         #siteInfo=as.matrix(si10), 
                         #multiInitVar=as.array(miv10), 
                         siteInfo=as.matrix(siteInfoX[200:300,]), 
                         multiInitVar=as.array(multiInitVarX[200:300,,]),
                         area=areasx[200:300],
                         #mortMod = 1.,
                         #multiThin=thinmat, #no disturbances, just init via thinmat
                         multiThin=thinmat_pharvtest[200:300,,],
                         multiNthin=rep(9, 101),
                         defaultThin = 0.,
                         ClCut = 0., 
                         fixBAinitClearcut = 0.,
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)

initPrebas_demo$siteInfo[1,2] <- 1 # first climID changed to 2, for whatever reason.

demorun<- regionPrebas(initPrebas_demo)

mout <- demorun$multiOut
distsites <- c(1, 4, 30, 96, 101) # subset of original data, including 5 sites with >20m3/ha disturbance
mout[1,1:5, 8, ,1]
mout[101,1:5, 8, ,1]

mout[1,1:5, "V", ,1] # check: vol reduction in yos 3 (= disturbance as thinning)
mout[1,1:5, "VroundWood", ,1] # check: no harvests
demorun$thinning[1,,] #pharvtrees=0

mout[distsites,3, "DeadWoodVolume", ,1]# no deadwood in yos 3 (thinning induced)
mout[distsites,99, "DeadWoodVolume", ,1]# deadwood at end of simulation (no mgmt --> reineke mort)
mout[distsites,3, "Vmort", ,1]# no mortality in yos 3 (thinning induced)
mout[distsites,99, "Vmort", ,1]# mortality in yos 99 (reineke)

plot_site(1)
plot_site(4)
plot_site(30)
plot_site(96)
plot_site(101)


save(initPrebas_demo, file="data/initprebas_demo_sites200-300.Rdata")


thinmat[2399,,]
thinmat_pharvtest[2399,,]

#### HARVEST TARGET/LIMIT ####
meanrem_plot=3
harvlim<- matrix(rep(nSites*meanrem_plot*areasx[1],100), ncol=1, nrow=100)

harvlim_stat<- matrix(harvlim_y1.98_noharvprior01_plateau14*1000, ncol=1, nrow=100)
harvlim_stat[1:3,1] <- 100
harvlim_stat2 <- harvlim_stat
harvlim_stat2[1:5,1] <- 100
harvlim_nomgmt <- harvlim_stat2
harvlim_nomgmt[,1] <- 100

#### RUN PREBAS ####

trun<- regionPrebas(initPrebas, HarvLim=harvlim_stat)# !! first 3 yos set to low harvests to check dist via thin
mout <- trun$multiOut

mout[2399,,8,,1]
mout[2399,,42,,1]
mout[2399,,30,,1]

av_ps[V_killedstorm>20, unique(id)]
mout[200,,8,,1]


pout<- trun
runname <- "dist0_pharv0_regmgmt_run5"
save(pout, file=paste0("data/prebasout/pout_", runname, ".Rdata"))








range(mout[,,"VroundWood",,1])
sum(mout[,,"VroundWood",,1]<0)
dc2sites<-av_gf[devclass==2, unique(id)]

mout[1739, 1:5, "VroundWood", ,1]
mout[1739, 1:5, 30, ,2]

mout[1739, 1:5, "VroundWood", ,1]
mout[,,"VroundWood",,1]<0


vrembelow0<- which(mout[,,"VroundWood",,1]<0)
thinmat_pharvtest[,,"pHarvTrees"][distthin] <- pharvtrees
mout[,,"VroundWood",,1][vrembelow0]
sum(mout[,,"VroundWood",,1][vrembelow0])*trun$areas[1]


runname <- ""
assign(paste0("pout_", runname), trun)
save(paste0("pout_", runname), file=paste0("data/prebasout/pout_", runname, ".Rdata"))

mout

assign(paste0("scen"), mout)

scen

#mout_nomgmt_v0.2 <- trun_nomgmt$multiOut
#save(mout_nomgmt_v0.2, file="data/mout_nomgmt_v0.2.Rdata")

trun$totHarv
trun$totHarv[3]/1e6/0.9
plot(trun$totHarv/1e6/0.9)


distsitesps <- av_ps[V_killedstorm>20, unique(id)]

distsites <- gf_gf[vkilled_tot>20, unique(id)]
#2189 2399 2507 2541 2542 2543 2555 2564 2572 2581

dc2sites <- av_gf[devclass==2, unique(id)]
# 1718 1719 1720 1721 1722 1723
dc3sites <- av_gf[devclass==3, unique(id)]
# 1830 1831 1832 1833 1834 1835 1836 1837 1838 1839 1840 

av_gf[id%in%dc2sites, hist(h)]
hist(mout[dc2sites, 1, "H",,1])

av_gf[id%in%dc3sites, hist(h)]
hist(mout[dc3sites, 1, "H",,1])


sx <- dc3sites[89]
av_gf[id==sx, h]
mout[sx, 1, "H",,1]
# checked a few, ok

sx <- dc2sites[123]
av_gf[id==sx, spec]
mout[sx, 5, "species",,1]
# checked a few, ok

sx <- dc2sites[22]

mout[sx, 1:10, 37,,1]
mout[sx, 1:10, 30,,1]



sx <- 1719

mout[sx, 1:20, "D",, 1]
av_gf[id==sx,]
thinmat[1719,,]

av_gf[devclass==2, id]






mout[2587, 1:8, "VroundWood", 1, 1]


mout_avg <- data.table(year=rep(1:100, 4), spec=rep(c("total","pine", "spruce", "birch"), each=100))
for(y in 1:100){
  # Volume
  mout_avg[year==y & spec=="total", v:=sum(mout[,y,"V",,1], na.rm=T)/nSites]
  pine<- which(mout[,1,"species",,1]==1 & mout[,1,"BA",,1]>0) #remove empty stands that get automatically assigned pine
  mout_avg[year==y & spec=="pine", v:=sum(mout[,y,"V",,1][pine])/nSites]
  spruce<- which(mout[,1,"species",,1]==2 & mout[,1,"BA",,1]>0)# same for others to keep things comparable
  mout_avg[year==y & spec=="spruce", v:=sum(mout[,y,"V",,1][spruce])/nSites]
  birch<- which(mout[,1,"species",,1]==3 & mout[,1,"BA",,1]>0)# same for others to keep things comparable
  mout_avg[year==y & spec=="birch", v:=sum(mout[,y,"V",,1][birch])/nSites]
  
  # gross growth  
  mout_avg[year==y & spec=="total", gg:=sum(mout[,y,"grossGrowth",,1], na.rm=T)/nSites]
  mout_avg[year==y & spec=="pine", gg:=sum(mout[,y,"grossGrowth",,1][pine])/nSites]
  mout_avg[year==y & spec=="spruce", gg:=sum(mout[,y,"grossGrowth",,1][spruce])/nSites]
  mout_avg[year==y & spec=="birch", gg:=sum(mout[,y,"grossGrowth",,1][birch])/nSites]
  
  # gross growth  
  mout_avg[year==y & spec=="total", mort:=sum(mout[,y,"Vmort",,1], na.rm=T)/nSites]
  mout_avg[year==y & spec=="pine", mort:=sum(mout[,y,"Vmort",,1][pine])/nSites]
  mout_avg[year==y & spec=="spruce", mort:=sum(mout[,y,"Vmort",,1][spruce])/nSites]
  mout_avg[year==y & spec=="birch", mort:=sum(mout[,y,"Vmort",,1][birch])/nSites]
  
  # age (take with a pinch of salt!)
  balarger0<- which(mout[,1,"BA",,1]>0) #remove empty stands that get automatically assigned pine
  
  mout_avg[year==y & spec=="total", age:=mean(mout[,y,"age",,1][balarger0], na.rm=T)]
  mout_avg[year==y & spec=="pine", age:=mean(mout[,y,"age",,1][pine])]
  mout_avg[year==y & spec=="spruce", age:=mean(mout[,y,"age",,1][spruce])]
  mout_avg[year==y & spec=="birch", age:=mean(mout[,y,"age",,1][birch])]
  
  mout_avg[year==y & spec=="total", remv:=sum(mout[,y,"VroundWood",,1][balarger0], na.rm=T)]
  mout_avg[year==y & spec=="pine", remv:=sum(mout[,y,"VroundWood",,1][pine])]
  mout_avg[year==y & spec=="spruce", remv:=sum(mout[,y,"VroundWood",,1][spruce])]
  mout_avg[year==y & spec=="birch", remv:=sum(mout[,y,"VroundWood",,1][birch])]
  
}
#varNames
#mout_avg

#mout_avg <- mout_avg_noharv_norescollect


pv <- ggplot(data=mout_avg, aes(x=year, y=v, col=spec))+
  geom_line()+
  ggtitle("Volume")+
  ylim(0, 500)

pmort <- ggplot(data=mout_avg, aes(x=year, y=mort, col=spec))+
  geom_line()+
  ggtitle("Mortality")

pgg <- ggplot(data=mout_avg, aes(x=year, y=gg, col=spec))+
  geom_line()+
  ggtitle("Gross growth")#+
#ylim(0,7)

page <- ggplot(data=mout_avg, aes(x=year, y=age, col=spec))+
  geom_line()+
  ggtitle("age")+
  ylim(0, 80)

prem1 <- ggplot(data=mout_avg, aes(x=year, y=remv, col=spec))+
  geom_line()+
  ggtitle("removals")

prem2 <- ggplot(data=mout_avg, aes(x=year, y=remv, col=spec))+
  geom_smooth()+ 
  geom_line()+
  ggtitle("removals")


pharv <- ggplot()+
  geom_line(data=data.table(trun$HarvLim), aes(x=1998:2097, y=V1, col="harvest limit"))+
  geom_line(data=data.table(trun$totHarv), aes(x=1998:2097, y=V1, col="realised harvests"))+
  ggtitle("total harvests")



pall<- ggarrange(pv, pmort, pgg, page, prem2, pharv, ncol=3, nrow=2, common.legend = T)
pall

av_ps[V_killedstorm>30, id]
plot_site(980)

#ggsave(pall, file="plots/prebrun_nomgmt_nodist_demo.pdf", width=16, height=9)
ggsave(pall, file="plots/prebrun_nomgmt_dist_norescollect_demo.pdf", width=16, height=9)

#mout_avg_noharv_norescollect <- mout_avg
#mout_avg_noharv_nodist <- mout_avg


trun$areas
trun$cutAreas
ggsave(pall, file="plots/prebrun_full_v0.2_thininit_distdemo.pdf", width=16, height=9)

##### HERE 29/7/23 ### 
# save mout to convert damaged volume to damaged ba to be inserted via thinning matrix
mout_littlemgmt1.3 <- mout
save(mout_littlemgmt1.3, file="data/mout_nomgmt.yos1-3.Rdata")



sum(mout[,2,30,,1]*1616/1e6)
sum(mout[,3,30,,1]*1616/1e6)
sum(mout[,4,30,,1]*1616/1e6)
sum(mout[,5,30,,1]*1616/1e6)
sum(mout[,6,30,,1]*1616/1e6)


bared4 <- thinmat_dists_v0.3_psgf[,4,"ba"]
hist(bared4[bared4>0])

av_gf



# check dclass implementation
dc1<- unique(av_gf[devclass==1, id]-10000+1681)

x <- 22
plot_site(dc1[x])
round(mout[dc1[x],1:14,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age"),1,1], 4)
thinmat[dc1[x],,]



dc2<- unique(av_gf[devclass==2, id]-10000+1681)

x <- 2 # # example stand, gapf#22 / 1703/10022: birch shelter + birch, pine seedlings
plot_site(dc2[x])
round(mout[dc2[x],1:30,c("species", "H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age", "N"),1,1], 4)
round(mout[dc2[x],1:30,c("species", "H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age", "N"),2,1], 4)
round(mout[dc2[x],1:30,c("species", "H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age", "N"),4,1], 4)
thinmat[dc2[x],,]
multiInitVarX[dc2[x],,]



x <- 5 # !! double birch stands!! // solved, double layer resolving wasn't applicable to devclass 2, now it is.
plot_site(dc2[x])
round(mout[dc2[x],1:30,c("species", "H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age", "N"),1,1], 4)
round(mout[dc2[x],1:30,c("species", "H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age", "N"),2,1], 4)
round(mout[dc2[x],1:30,c("species", "H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age", "N"),4,1], 4)
thinmat[dc2[x],,]
multiInitVarX[dc2[x],,]

###########

#mout[1,29:40,"D",,1]
#mout[1,29:40,"Hc_base",,1]
#mout[1,29:40,"V",,1]
round(mout[1,1:14,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age"),1,1], 4)
round(mout[1,1:14,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age"),2,1], 4)
round(mout[1,1:14,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age"),3,1], 4)
varNames

mout[1, 1:14,,1,1]
mout[1, 5:8,,1,1]
mout_all[age<15 & age>9 & sitetype==3 & species==2,]





rbind(mout_all[age==10 & sitetype==3 & species==2,], t(data.frame(mout[1, 5,,2,1])))# year of 'insert'
rbind(mout_all[age==11 & sitetype==3 & species==2,], t(data.frame(mout[1, 6,,2,1])))# next year, first with 'complete' data


# 
# modOut(year,11,ijj,1) = initClearcut(1)
# modOut(year,2,ijj,1) = 0.
# modOut(year,12,ijj,1) = initClearcut(2)
# modOut(year,14,ijj,1) = initClearcut(4)
# modOut(year,16,ijj,1) = pCrobas(38,species)/pCrobas(15,species) * (initClearcut(1) - &
#                                                                      initClearcut(4))**pCrobas(11,species)!A = p_ksi/p_rhof * Lc**p_z



mout[1, 5,,1,1]


mout[2,,"Ac",1,1]

#write.csv(mout[1, 29:35,,1,1], file="data/initviathin_shortlived.demo_v1.csv")

# 
# 
# 
# 
# load("data/prebruns_devclass3init_v0.1.Rdata")
# 
# mout_all[sitetype==3 & species==2, c("H", "D", "BA", "Hc_base", "Ac", "N")]
# names(mout_all)
# 
# 
# 
# 
# # try out manual thinninga
# #thinning(nSites,maxThin,10)
# thinningX <- array(NA, dim=c(nSites, 6, 10), dimnames = list(site=c(1:nSites), thinningnum=c(1:6), vars=c("yos", "siteID", "layer", "h", "dbh", "ba", "hc", "fractionswitch", "dens_postthin", "Ac"))
# )
# 
# # A matrix with thinnig inputs. Rows correspond to a thinning event. Column 1 year from the start of the simulation; column 2 is siteID; column 3 layer where thinnings are carried out; column 4 to 7 stand variables (H, D, B, Hc); column 8 parameter that indicates if the stand variables (column 4:7) are provided as fraction of the actual model outputs (value=1 means that fraction is used); column 9 is the stand density after thinning if its value is not -999; colum 10 is Sapwood area of average tree at crown base (m2) if its value is not -999 (see examples).
# 
# thinningX[1,,]
# 
# thinningX[1,1,"yos"] <- 20
# thinningX[1,1,"siteID"] <- 10001
# thinningX[1,1,"layer"] <- 1
# thinningX[1,1,"h"] <- 8
# thinningX[1,1,"dbh"] <- 12
# thinningX[1,1,"ba"] <- 8
# thinningX[1,1,"hc"] <- NA
# thinningX[1,1,"fractionswitch"] <- 0
# thinningX[1,1,"dens_postthin"] <- -999
# thinningX[1,1,"Ac"] <- -999
# 
# thinningX[1,2,"yos"] <- 20
# thinningX[1,2,"siteID"] <- 10001
# thinningX[1,2,"layer"] <- 2
# thinningX[1,2,"h"] <- 9
# thinningX[1,2,"dbh"] <- 14
# thinningX[1,2,"ba"] <- 8
# thinningX[1,2,"hc"] <- NA
# thinningX[1,2,"fractionswitch"] <- 0
# thinningX[1,2,"dens_postthin"] <- -999
# thinningX[1,2,"Ac"] <- -999
# 
# thinningX[1,, ]
# 
# trun <- regionPrebas(initPrebas, HarvLim=harvlim, thinning=thinningX)
# ?prebas
# 
# mout <- trun$multiOut
# plot_site(1)
# 
# mout[,1,4,,1]
# 
# 
# 
# 
