.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)

source("r/functions.R")

# multiInitVarX constructed in 
source("r/nfi.to.init_v0.2.R")
# siteInfo constructed in 
source("r/nfi.to.siteinfo_v0.2.R")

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



#siteInfoX[5:6,"siteType"] <- 2 # testing

# multiInitVarX[,1,3]
# initPrebas$multiInitVar[,1,3]
# initPrebas$multiInitVar[,2,6]
# mout[1,,"age",3,1]

nYears=100
nSites=1717
initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), siteInfo=as.matrix(siteInfoX), multiInitVar=multiInitVarX, mortMod = 1,
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)


#?InitMultiSite
# harvests extremely high in first year without harvlim / everything considered mature is harvested straight away
# set preliminary one here (~4m3/ha/y) (1ha/plot)
harvlim<- matrix(rep(7000,100), ncol=1, nrow=100)


initPrebas$siteInfo[1,2] <- 1 # first climID changed to 2, for whatever reason.
# which(is.na(initPrebas$multiInitVar), arr.ind = T)
# initPrebas$multiInitVar[which(is.na(initPrebas$multiInitVar), arr.ind = T)] <- 15
# 
# 
# str(initPrebas$multiInitVar)

# run model
trun <- regionPrebas(initPrebas, HarvLim=harvlim)

mout<- trun$multiOut

# check total harvests
harvests <- data.table(yos=1:100, harvests=0)
for(yearx in 1:100){
  harvests[yearx, 2] <- sum(mout[,yearx,37,,1], na.rm=T)
}
harvests
trun$totHarv #hrrrrm.

# site 5: birch suppresses spruce, site 6: spruce suppresses birch
# site 3: 3 spec

demo<- plot_site(5)
demo

mout[1:6,1,"sitetype",1,1]


#ggsave(demo, file="plots/demo_s6_sprucesupressesbirch.pdf", height=9, width=16)

# probably a height effect; in site 5, birch outgrows spruce after some years
# competition: layer 1 only competes with itself, the second with itself and layer 1 and so on
# --- but what's the ranking based on? just h? or is crown length considered as well?


# 
# 
# pin[id==5,]
# pin[id==6,]
# 
# 
# mout[6,,"H",, 1]
# mout[6,1,"species",, 1]
# 
# mout[5, 1, "species", 1:2, 1]
# mout[5, 1:10, "H", 1:2, 1]
# mout[5, 1:10, "Vmort", 1:2, 1]
# 
# 
# mout[1,,30,,1]
# mout[1,60,,1:2,1]
# 
# mout[1,,"Rh",,1]
# 
# trun$totHarv
# demo<- plot_site(3)
# demo
# 
# mout[3,,"H",, 1]
# 

# # ATTENTION: this weighs all non-zero BA layers equally
# # i.e. first years after regeneration are ignored, and a single stand with 3 layers has the same weight as 3 single-layer
# res_aggr <- data.table(year=1:100, v=0, h=0, D=0, BA=0, age=0, mort=0)
# for(yearx in 1:100){
#   for(sitex in 1:nSites)
#     
#     yearx=10
#     sitex=3
#     <- sum(mout[sitex, yearx, "V", ,1][mout[sitex, yearx, "BA", ,1]>0])
#     
#     res_aggr[yearx, 2] <- mean(mout[, yearx, "V", ,1][mout[, yearx, "BA", ,1]>0])
# 
#   
#   res_aggr[yearx, 3] <- mean(mout[, yearx, "H", ,1][mout[, yearx, "BA", ,1]>0])
# res_aggr[yearx, 4] <- mean(mout[, yearx, "D", ,1][mout[, yearx, "BA", ,1]>0])
# res_aggr[yearx, 5] <- mean(mout[, yearx, "BA", ,1][mout[, yearx, "BA", ,1]>0])
# res_aggr[yearx, 6] <- mean(mout[, yearx, "age", 1,1])
# res_aggr[yearx, 7] <- mean(mout[, yearx, "Vmort", ,1][mout[, yearx, "BA", ,1]>0])
# }
# 
# res_aggr




# AGGREGATE SUMMARY VARIABLES
# note: gross growth now excludes regenreating stands until they have a BA>0
res_aggr2 <- data.table(year=1:100, v=0, age=0, vmort=0, grossgrowth=0)
for(yearx in 1:100){
  vx <- agex <- vmortx <- grossgrowthx <- 0
  for(sitex in 1:nSites){
    vx=vx+sum(mout[sitex, yearx, "V", ,1])
    agex=agex+max(mout[sitex, yearx, "age", ,1])
    vmortx=vmortx+sum(mout[sitex, yearx, "Vmort", ,1])
    grossgrowthx=grossgrowthx+sum(mout[sitex, yearx, 43, ,1][mout[sitex, yearx, "BA", ,1]>0])
    }
  res_aggr2[yearx, 2]<- vx/nSites
  res_aggr2[yearx, 3]<- agex/nSites
  res_aggr2[yearx, 4]<- vmortx/nSites
  res_aggr2[yearx, 5]<- grossgrowthx/nSites
  }
res_aggr2

pv <- ggplot(data=res_aggr2, aes(x=year, y=v))+
  geom_line()+
  ggtitle("mean V")
pa <- ggplot(data=res_aggr2, aes(x=year, y=age))+
  geom_line()+
  ggtitle("mean age")
pm <- ggplot(data=res_aggr2, aes(x=year, y=vmort))+
  geom_line()+
  ggtitle("mean mortality")
pgg <- ggplot(data=res_aggr2, aes(x=year, y=grossgrowth))+
  geom_line()+
  ggtitle("mean gross growth")

ggarrange(pv, pa, pm, pgg, ncol=2, nrow=2)





# PLOTTING AGE STRUCTURE
p <- list()
for(yearx in c(1, seq(20, 100, 20))){
  for(sitex in 1:nSites){
    ages <- data.table(site=1:nSites, age=mout[, yearx, "age", 1,1])
  }
  
      listplace=ifelse(yearx==1, 1, yearx/20+1)
      p[[listplace]]<- ggplot(data=ages, aes(x=age))+
      geom_histogram(binwidth=10, col="grey", fill="steelblue")+
      ggtitle(paste0("Age structure in YOS ", yearx))+
      xlim(1,420)
    
}

p_agestructure <- do.call(ggarrange,p)
p_agestructure

  max(mout[, yearx, "age", 1,1])
  
  
  






res_aggr2




moutdt<- as.data.table(mout)
str(moutdt)

varx <- "age"

tempres <- moutdt[variable==varx & status=="stand", max(value), by=.(site, year)]
tempres2<- tempres[, mean(V1), by=year]

ggplot(tempres2, aes(x=year, y=V1))+
  geom_line()+
  ggtitle(paste0(varx))


varx <- "V"

tempres <- moutdt[variable==varx & status=="stand", sum(value), by=.(site, year)]
tempres2<- tempres[, mean(V1), by=year]

ggplot(tempres2, aes(x=year, y=V1))+
  geom_line()+
  ggtitle(paste0(varx))


varx <- "H"

tempres <- moutdt[variable==varx & status=="stand", max(value), by=.(site, year)]
tempres2<- tempres[, mean(V1), by=year]

ggplot(tempres2, aes(x=year, y=V1))+
  geom_line()+
  ggtitle(paste0(varx))



varx <- "D"

tempres <- moutdt[variable==varx & status=="stand", mean(value), by=.(site, year)]
tempres2<- tempres[, mean(V1), by=year]

ggplot(tempres2, aes(x=year, y=V1))+
  geom_line()+
  ggtitle(paste0(varx))











tempres[site<=10 & year==10,]
rowSums(mout[1:10,10, "V", ,1])





ggplot(tempres2, aes(x=year, y=V1))+
  geom_line()+
  ggtitle(paste0(varx))






res_aggr

mout[1,,"BA",1,1]
mout[1,1,"species",,1]


hist(mout[, yearx, "age", 1,1][mout[, yearx, "age", 1,1]>0])



initPrebas$multiInitVar[1:10,,]





ggplot(data=res_aggr, aes(x=year, y=v))+
  geom_line()




warnings()

pin[is.na(age) & ba>0, .(id, layer, d, h)]
ageNAs<- pin[is.na(age) & ba>0, id]


mout[ageNAs,1,c("age", "H"), 4,1]
mout[30,1,"age", ,1]



testsite=5
mout[testsite,,"N",,1]


testsite=3
# trun$multiInitVar doesn't line up with multiInitVarX (input) and multiout 
multiInitVarX[testsite,,] # input for initialisation
initPrebas$multiInitVar[testsite,,]
mout[testsite,1,c("species", "age", "H", "D", "BA"),,1] #output, including one year's growth
multiInitVarX[testsite,,] # input for initialisation
trun$multiInitVar[testsite,,] # three layers with identical species, and similar relative BA configuration, but all else looks like a different stand
mout[testsite,100,c("species", "age", "H", "D", "BA"),,1] #output, including one year's growth

regionPrebas


testsite=16
# trun$multiInitVar doesn't line up with multiInitVarX (input) and multiout 
multiInitVarX[testsite,,] # input for initialisation
initPrebas$multiInitVar[testsite,,]
mout[testsite,1,c("species", "age", "H", "D", "BA"),,1] #output, including one year's growth
multiInitVarX[testsite,,] # input for initialisation
trun$multiInitVar[testsite,,] # three layers with identical species, and similar relative BA configuration, but all else looks like a different stand
regionPrebas


testsite=3
multiInitVarX[testsite,,] # input for initialisation
trun$multiInitVar[testsite,,] # three layers with identical species, and similar relative BA configuration, but all else looks like a different stand
testsite=16
multiInitVarX[testsite,,] # input for initialisation
trun$multiInitVar[testsite,,] #

testsite=77
multiInitVarX[testsite,,] # input for initialisation
trun$multiInitVar[testsite,,] #


testsite=321
round(multiInitVarX[testsite,,]) # input for initialisation
round(trun$multiInitVar[testsite,,]) #





testsite=14
# trun$multiInitVar doesn't line up with multiInitVarX (input) and multiout 
multiInitVarX[testsite,,] # input for initialisation
initPrebas$multiInitVar[testsite,,]
mout[testsite,1,c("species", "age", "H", "D", "BA"),,1] #output, including one year's growth
trun$multiInitVar[testsite,,] # three layers with identical species, and similar relative BA configuration, but all else looks like a different stand




mout[testsite,100,c("species", "age", "H", "D", "BA"),,1] #output, including one year's growth






testsite=88
# trun$multiInitVar doesn't line up with multiInitVarX (input) and multiout 
multiInitVarX[testsite,,] # input for initialisation
mout[testsite,1,c("species", "D", "H", "age", "BA"),,1] #output, including one year's growth
trun$multiInitVar[testsite,,] # three layers with identical species, and similar relative BA configuration, but all else is off


str(initPrebas)
initPrebas$multiInitVar[3,,]




multiInitVarX[1,3,1]%in%trun$multiInitVar[,3,]


max(multiInitVarX[,2,])

which(trun$multiInitVar[,3,]==trun$multiInitVar[1,3,1], arr.ind=T)






mout[3,1,"species",,1]
mout[3,1,"sitetype",,1]

mout[3,,"H",,1]
mout[3,,"D",,1]
# if pine is converted to spruce: higher dbh and h growth for birch in first rotation, other way after clearcut

# site 3: all three species, pine not growing at all from the start, and hence dying 
mout[3,1,,2,1]



# very small hcs
mout[3,,"Hc_base",, 1]
mout[3,,"Hc_base",1, 1]
mout[3,,"Hc_base",2, 1]

range(mout[,1,14,,1])
hist(mout[,1,14,,1], breaks=300) #note: this includes all 'true' zeroes of empty layers. nevertheless: virtually all crown reach to the ground.
hist(mout[,1,14,,1], xlim=c(0,2), breaks=300)

# check init
trun$multiInitVarX[,6,]
hist(trun$multiInitVarX[,6,])
activelayers<- which(trun$multiInitVarX[,"H",]!=0)
hist(trun$multiInitVarX[,6,][activelayers])
# --> sensible crown base in initialisation
# set to ±0 in the first yos??

trun$multiInitVar[3,,]
dat[id==3, ]

mout[16,,"V",,1]


plot_site(16)
###########################################
# 
#  
# sitex=3
# 
# trun$areas
# 
# 
# mout[sitex,1,"species",,1]
# mout[sitex,,"V",,1]
# mout[sitex,,"D",,1]
# mout[sitex,,"H",,1]
# mout[sitex,,"N",,1]
# 
# sum(mout[3,1,37,,1], na.rm=T)
# mout[3,1,37,,1]
# 
# plot_site(5)
# 
# trun$multiInitVarX[3,,]
# 
# str(trun$multiInitVarX)
# 
# 
# sum(mout[2,40,37,,1])
# 



multiInitVarX[99,,]
trun$multiInitVar[99,,]






trun$multiInitVar[3,,]
multiInitVarX[3,,]


trun$multiInitVar[]

mout[55,1,12,1,1]
which(trun$multiInitVar[, 4,1]==13.32731)

mout[4,1,c("D", "BA", "H", "species"),,1]
multiInitVarX[4,,]

any(miv[,,]==84)



max(multiInitVarX[,2,])
any(miv[,,]==364)


which(miv[,,]==147, arr.ind = T)

which(multiInitVarX[,,]==147, arr.ind = T)


miv[16,,]


miv[]
miv[,,]

miv

miv[1,,]





which(miv[,1,1]==16)



miv <- trun$multiInitVar
siteinfo <- trun$siteInfo
siteorder<- trun$siteOrder


sitex <- 4 #4: mout & multiInitVarX consistent, but in trun$multiInitVarX, the stand seems to be clearcut 9 years ago, all zeroes -- ???

miv[sitex,,]
mout[sitex,1,c(4,7,11,12,13,14),,1]
multiInitVarX[sitex,,]

miv[sitex,,]
multiInitVarX[sitex,,]
multiInitVarX[sitex,,]

miv[,7,1] <- siteorder[,1]
str(siteorder)

miv_dt <- as.data.table(miv)
miv_dt[, sitex:=rep(siteorder[,1], each=6*7)]




miv_dt[sitex==4 & variable=="H",]
multiInitVarX[4,,]


miv_dt[1:100,,]


age85sites<- miv_dt[variable=="age" & value==85, unique(site)]

miv_dt[site%in%age85sites & variable=="H", ]

multiInitVarX[6,,]


miv_dt[variable=="age" & value==117,]


miv[,3]



mivx_dt <- as.data.table(multiInitVarX)

miv_dt


miv_dt[variable=="Ac", value:=max(value), by=site]

order(miv_dt, c("value", "layer"))
miv_dt[, site:=max(value)]




plot_site(4)


siteinfo
which(siteorder==sitex)[1]
miv[1272,,]
miv[1:4,,1:3]


mout[1:4,1,c(4,7,11,12,13,14),1:3,1]


miv[1:10,2,]
mout[1:10,1,7,,1]
multiInitVarX[1:10,2,]

