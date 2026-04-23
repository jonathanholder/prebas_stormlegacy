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


nSites <- nrow(siteInfoX)
maxNlayers <- 6
nYears <- 100



# nsitescheck <- 2
# si10<- siteInfoX[1:nsitescheck,]
# miv10<- multiInitVarX[1:nsitescheck,,]
# nSites <- nsitescheck
# 
# multiInitVarX[1,,]
# initPrebas$multiInitVar[1,,]
# 


nYears
nSites
dim(siteInfoX)
dim(multiInitVarX)
length(areasx)
dim(thinmat_dists_v0.2)
initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), 
                         #initPrebas=initmultisite2(nYearsMS = rep(nYears, nSites), 
                         #siteInfo=as.matrix(si10), 
                         #multiInitVar=as.array(miv10), 
                         siteInfo=as.matrix(siteInfoX), 
                         multiInitVar=as.array(multiInitVarX),
                         area=areasx,
                         #mortMod = 1.,
                         #multiThin=thinmat,
                         multiThin=thinmat_dists_v0.3_psgf,
                         multiNthin=rep(9, nSites),
                         defaultThin = 1.,
                         fixBAinitClarcut = 0.,
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)



initPrebas$multiInitVar[1,,]
#initPrebas$initClearcut

initPrebas$multiInitVar[1,,]
# initPrebas$multiInitVar[2,,]
# initPrebas$multiInitVar[3,,]
# initPrebas$multiInitVar[4,,]
# initPrebas$multiInitVar[5,,]
# 
initPrebas$thinning[1,, ]
# initPrebas$thinning[2,, ]
# initPrebas$thinning[3,, ]
#str(initPrebas)

initPrebas$siteInfo[1,2] <- 1 # first climID changed to 2, for whatever reason.

meanrem_plot=3
harvlim<- matrix(rep(nSites*meanrem_plot*areasx[1],100), ncol=1, nrow=100)

harvlim_stat<- matrix(harvlim_y1.98_noharvprior01_plateau14*1000, ncol=1, nrow=100)
harvlim_stat[1:3,1] <- 500
harvlim_stat2 <- harvlim_stat
harvlim_stat2[1:5,1] <- 500
harvlim_nomgmt <- harvlim_stat2
harvlim_nomgmt[,1] <- 500

### export init for francesco ###



#s <- Sys.time()
#trun <- regionPrebas(initPrebas, HarvLim=harvlim_stat2)# !! first 5 yos set to low harvests to check dist via thin
#Sys.time()-s



trun_nomgmt <- regionPrebas(initPrebas, HarvLim=harvlim_nomgmt)# !! first 5 yos set to low harvests to check dist via thin

trun_nomgmt$multiOut[2399,3,"V",1,1]

#mout_nomgmt_v0.2 <- trun_nomgmt$multiOut
#save(mout_nomgmt_v0.2, file="data/mout_nomgmt_v0.2.Rdata")

trun_nomgmt$totHarv
trun_nomgmt$totHarv[3]/1e6/0.9
plot(trun_nomgmt$totHarv/1e6/0.9)

distsites <- av_gf[vkilled_tot>20, unique(id)]

#2189 2399 2507 2541 2542 2543 2555 2564 2572 2581

mout <- trun_nomgmt$multiOut

plot_site(2581)


gschange_yos23<- mout_nom[1682:2616, 2, 30,1,1]-mout_nom[1682:2616, 3, 30,1,1]
hist(gschange_yos23)
  
mout_nom[2399, , 30,,1]
av_gf[id==2399,]

mout_nom[2399, , 37,,1]
thinmat_dists_v0.3_psgf[2399,,]




(17.54715 +4.921371 )/0.9


vrem_gf<- mout_nom[1682:2616, 3, 37,,1]

distsites <- av_gf[vkilled_tot>20, unique(id)]

#2189 2399 2507 2541 2542 2543 2555 2564 2572 2581
thinmat_dists_v0.3_psgf[2399,,]
av_gf[id==2399,]



sitex <- 2189
mout_nom[sitex, 3, 37,,1]
sum(mout_nom[sitex, 3, 37,,1])/0.9
av_gf[id==sitex & layer==1, vkilled_tot]
# larger rems in prebas
sitex <- 2399
mout_nom[sitex, 3, 37,,1]
sum(mout_nom[sitex, 3, 37,,1])/0.9
av_gf[id==sitex & layer==1, vkilled_tot]
# identical
sitex <- 2507
mout_nom[sitex, 3, 37,,1]
sum(mout_nom[sitex, 3, 37,,1])/0.9
av_gf[id==sitex & layer==1, vkilled_tot]
# no disturbance
sitex <- 2541
mout_nom[sitex, 3, 37,,1]
sum(mout_nom[sitex, 3, 37,,1])/0.9
sum(mout_nom[sitex, 3, 30,,1])
thinmat_dists_v0.3_psgf[2541,,]
av_gf[id==sitex & layer==1, vkilled_tot]
# identical
sitex <-2542
mout_nom[sitex, 3, 37,,1]
sum(mout_nom[sitex, 3, 37,,1])/0.9
av_gf[id==sitex & layer==1, vkilled_tot]
# identical



hist(vrem_gf)

thinmat_dists_v0.3_psgf[2399,,]


sum(thinmat_dists_v0.3_psgf[1682:2616,4,"ba"]!=0)

which(thinmat_dists_v0.3_psgf[1682:2616,4,"ba"]!=0)
which(thinmat_dists_v0.3_psgf[1:1681,4,"ba"]!=0)

thinmat_dists_v0.3_psgf[1:100,4,]

# > just one dist thinning in gapfilled data

plot(trun_nomgmt$totHarv)
mout <- trun_nomgmt$multiOut
### checking nomgmt run with ps disturbances in thinmat (not implemented for gapfilled yet)
# looks like this is only working for pine as of now
# not: slots in thinmat fixed; thinningnum 4 = pin, 5=spruce, 6=birch (1-3 reserved for stand initiation via thinmat...)


distsites<- unique(av_ps[V_killedstorm>30,id])

plot_site(300)
mout[300,, c("V"),,1]
thinmat_dists_v0.2[300,,]
# works in all three layers 
# layers directly correspond to thinmat order (1,2,3 in slots 4,5,6)


plot_site(38)
mout[38,1:5, c("V"),,1]
mout[38,1:5, c("species"),,1]

thinmat_dists_v0.2[38,,]
# works only in layer 3 ( thinmat slot 4, i.e. first)

plot_site(203)
mout[203,1:5, c("V"),,1]
thinmat_dists_v0.2[203,,]
# works in all three layers 
# layers directly correspond to thinmat order (1,2,3 in slots 4,5,6)


plot_site(409)
mout[203,, c("V"),,1]
thinmat_dists_v0.2[203,,]
# single layer stand, works


sitexx <- 410 
plot_site(sitexx)
mout[sitexx,, c("V"),,1]
thinmat_dists_v0.2[sitexx,,]
# negative ba, probably the vkilledtrees is higher than what prebas estimates for growing stock
# TODO, but not relevant for problem here

sitexx <- 900 
plot_site(sitexx)
mout[sitexx,1:5, c("V"),,1]
thinmat_dists_v0.2[sitexx,,]

# not worrking at all
# reversed order of layers in thinmat
# try changing this manually
distsites


sitexx <- 690 
plot_site(sitexx)
mout[sitexx,1:5, c("V"),,1]
thinmat_dists_v0.2[sitexx,,]

sitexx <- 957 
plot_site(sitexx)
mout[sitexx,1:5, c("V"),,1]
thinmat_dists_v0.2[sitexx,,]







#save(initPrebas, harvlim, file="data/prebas_initviathin_demo_francesco.RData")

mout <- trun_nomgmt2$multiOut
plot_site(900)


trun$multiInitVar[2003,,]
trun$thinning[2003, ,]

av_gf[id==(2004-1681+10000),]


multiInitVarX[2003,,]
trun$multiInitVar[2003,,]

dc2_ids<- av_gf[devclass==2, id]

73+1681

plot_site(1681+38)
plot_site(1681+100)
mout[1781,1:5, "N",,1]

mout[1719,1:5, "N",,1]
#thinmat_dists_v0.2[1722,1,1] <- 1
mout[1722,1,,,1]
trun$thinning[1722,1,1]
mout[1722,1,,,1]


plot_site(1722)
unique(av_ps[V_killedstorm>10,id])

av_ps[id==200,]
thinmat_dists_v0.2[200,,]
plot_site(200)

av_ps[id==20,]
thinmat_dists_v0.2[20,,]
plot_site(20)
mout[20,1:5,"N",1,1]


## DISTURBANCE THINNING
# seems to be working for pine only.
mout[200,1:5,"N", ,1]



thinmat

mout[38,2:4,c("species", "V", "BA", "VroundWood"),1,1]
mout[38,2:4,c("species", "V", "BA","VroundWood" ),2,1]
mout[38,2:4,c("species", "V", "BA", "VroundWood" ),3,1]


### HERE 19/7/23 ####
trun$thinning[38,,]
# seems to have worked only in layer 3 (pine)
# ---> CHECK THIS!!
# (other issue: no VroundWood, even if this is applied)


mout[1800:1810, 4, "V", 1,1]
mout[1800, , "V", 1,1]


trun$thinning[1800,,]
av_gf[id==10119,]


thinmat_dists_v0.2[1802,,]
mout[1802, , "V", 1,1]


thinmat_dists_v0.2[1803,,]
mout[1803, , "V", 1,1]



mout <- trun$multiOut
plot_site(1802)
plot_site(1803)




mout[5, 1, 7, 1, 1]

mout[1:20, 4, "V", 1,1]








plot_site(5)
plot_site(6)

trun$thinning[6,,]
trun$multiInitVar[6,,]
av_ps[id==6,]



#trun$areas
trun$totHarv
trun$HarvLim





xy <- 1
plot_site(xy) #
plot_site(1681+22) #



trun$multiInitVar[1681+22,,]
trun$thinning[1681+22,,]
mout[1681+22,1:10,,1,1]
av_gf[id==10022,]

round(mout[1681+22,1:14,c("species", "H", "D", "BA", "V",  "N", "Hc_base", "Ac", "Vmort", "age"),,1], 4)

initPrebas$multiInitVar[24,,]

mout <- trun$multiOut
plot_site(2)

plot_site(1681+22)
plot_site(1681+18)


trun$multiInitVar[1681+18,,]
trun$thinning[1681+18,,]
round(mout[1681+18,1:14,c("species", "H", "D", "BA", "V",  "N", "Hc_base", "Ac", "Vmort", "age"),,1], 4)

mout[1681+22,,,1,1]

thinmat[1681+22,,]
#plot_site(3)
#plot_site(4)
#initPrebas$multiInitVar[1,,]
nSites
mout_avg <- data.table(year=rep(1:100, 4), spec=rep(c("total","pine", "spruce", "birch"), each=100))
for(y in 1:100){
  # Volume
  mout_avg[year==y & spec=="total", v:=sum(mout[,y,"V",,1])/nSites]
  pine<- which(mout[,1,"species",,1]==1 & mout[,1,"BA",,1]>0) #remove empty stands that get automatically assigned pine
  mout_avg[year==y & spec=="pine", v:=sum(mout[,y,"V",,1][pine])/nSites]
  spruce<- which(mout[,1,"species",,1]==2 & mout[,1,"BA",,1]>0)# same for others to keep things comparable
  mout_avg[year==y & spec=="spruce", v:=sum(mout[,y,"V",,1][spruce])/nSites]
  birch<- which(mout[,1,"species",,1]==3 & mout[,1,"BA",,1]>0)# same for others to keep things comparable
  mout_avg[year==y & spec=="birch", v:=sum(mout[,y,"V",,1][birch])/nSites]
  
  # gross growth  
  mout_avg[year==y & spec=="total", gg:=sum(mout[,y,"grossGrowth",,1])/nSites]
  mout_avg[year==y & spec=="pine", gg:=sum(mout[,y,"grossGrowth",,1][pine])/nSites]
  mout_avg[year==y & spec=="spruce", gg:=sum(mout[,y,"grossGrowth",,1][spruce])/nSites]
  mout_avg[year==y & spec=="birch", gg:=sum(mout[,y,"grossGrowth",,1][birch])/nSites]
  
  # gross growth  
  mout_avg[year==y & spec=="total", mort:=sum(mout[,y,"Vmort",,1])/nSites]
  mout_avg[year==y & spec=="pine", mort:=sum(mout[,y,"Vmort",,1][pine])/nSites]
  mout_avg[year==y & spec=="spruce", mort:=sum(mout[,y,"Vmort",,1][spruce])/nSites]
  mout_avg[year==y & spec=="birch", mort:=sum(mout[,y,"Vmort",,1][birch])/nSites]
  
  # age (take with a pinch of salt!)
  balarger0<- which(mout[,1,"BA",,1]>0) #remove empty stands that get automatically assigned pine
  
  mout_avg[year==y & spec=="total", age:=mean(mout[,y,"age",,1][balarger0])]
  mout_avg[year==y & spec=="pine", age:=mean(mout[,y,"age",,1][pine])]
  mout_avg[year==y & spec=="spruce", age:=mean(mout[,y,"age",,1][spruce])]
  mout_avg[year==y & spec=="birch", age:=mean(mout[,y,"age",,1][birch])]
  
  mout_avg[year==y & spec=="total", remv:=sum(mout[,y,"VroundWood",,1][balarger0])]
  mout_avg[year==y & spec=="pine", remv:=sum(mout[,y,"VroundWood",,1][pine])]
  mout_avg[year==y & spec=="spruce", remv:=sum(mout[,y,"VroundWood",,1][spruce])]
  mout_avg[year==y & spec=="birch", remv:=sum(mout[,y,"VroundWood",,1][birch])]
  
}
#varNames
#mout_avg




pv <- ggplot(data=mout_avg, aes(x=year, y=v, col=spec))+
  geom_line()+
  ggtitle("Volume")+
  ylim(0, 220)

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




ggsave(pall, file="plots/prebrun_full_v0.2_thininit_distdemo.pdf", width=16, height=9)

##### HERE 29/7/23 ### 
# save mout to convert damaged volume to damaged ba to be inserted via thinning matrix
mout_littlemgmt1.3 <- mout
save(mout_littlemgmt1.3, file="data/mout_nomgmt.yos1-3.Rdata")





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
