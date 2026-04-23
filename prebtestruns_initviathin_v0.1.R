.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
library(devtools)
vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
install_github("ForModLabUHel/Rprebasso", ref=vPREBAS)

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)

source("r/functions.R")
load("data/siteInfo_ps.gapf_v0.1.Rdata")


pin_gapf<- fread("data/prebin_addvars_gapf_v0.1.csv")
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

# just 5 sites for testing (from NFI inpur)
pint<- pin_gapf[1:30,]

nSites <- pint[, length(unique(id))]
maxNlayers <- 6


multiInitVarX <- (array(NA, dim=c(nSites, 7, maxNlayers) , dimnames = list(site=c(1:nSites), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c(1:maxNlayers))))



siteInfoX <- siteInfoX[1:5,]

dim(multiInitVarX)









for(sitex in 1:nSites){
  print(sitex)
  
  multiInitVarX[sitex,1,] <- pint[id==sitex+10000, spec]
  multiInitVarX[sitex,2,] <- pint[id==sitex+10000, age]
  multiInitVarX[sitex,3,] <- pint[id==sitex+10000, h]
  multiInitVarX[sitex,4,] <- pint[id==sitex+10000, dbh]
  multiInitVarX[sitex,5,] <- pint[id==sitex+10000, ba]
  multiInitVarX[sitex,6,] <- ifelse(pint[id==sitex+10000, h]==0, 0, NA) # InitMultiSite cannot handle h=0 and hc = NA, needs to be set to 0 for empty layers
}

harvlim<- matrix(rep(1000,100), ncol=1, nrow=100)


# set everything to 0 for site 1
# to test stand initiation via thinning matrix
# 
# # note: regionprebas cannot automatically initiate stands if there are also sites with init values as of now.
# 
multiInitVarX[1,1,1:3 ] <- 2 #spec
multiInitVarX[1,2, 1:3] <- 1 #age
multiInitVarX[1,3,1:3 ] <- 1.31 #h
multiInitVarX[1,4,1:3 ] <- 0.5 #dbh
multiInitVarX[1,5,1:3 ] <- 0 #ba
multiInitVarX[1,6,1:3 ] <- 0.2 # hc
multiInitVarX[1,7,1:3 ] <- NA # ac
# 1.31  0.5 0.0431969  0.2 
# 
# multiInitVarX[1,,]
# 
# multiInitVarX[,4,]
# species can't be inserted via thinning matrix, so set this here
multiInitVarX[1,1, 1] <- 3 #spec
multiInitVarX[1,1, 2] <- 2 #spec
multiInitVarX[1,1, 3] <- 1 #spec


#### THINNINGS FOR STAND INITITIATION ####
# try out manual thinning
#thinning(nSites,maxThin,10)
thinningX <- array(0, dim=c(nSites, 3, 10), dimnames = list(site=c(1:nSites), thinningnum=c(1:3), vars=c("yos", "siteID", "layer", "h", "dbh", "ba", "hc", "fractionswitch", "dens_postthin", "Ac"))
)

# A matrix with thinnig inputs. Rows correspond to a thinning event. Column 1 year from the start of the simulation; column 2 is siteID; column 3 layer where thinnings are carried out; column 4 to 7 stand variables (H, D, B, Hc); column 8 parameter that indicates if the stand variables (column 4:7) are provided as fraction of the actual model outputs (value=1 means that fraction is used); column 9 is the stand density after thinning if its value is not -999; colum 10 is Sapwood area of average tree at crown base (m2) if its value is not -999 (see examples).
thinningX[1,,]

# thinningX[1,1,"yos"] <- 25
# thinningX[1,1,"siteID"] <- 10001
# thinningX[1,1,"layer"] <- 1
# thinningX[1,1,"h"] <- 8
# thinningX[1,1,"dbh"] <- 12
# thinningX[1,1,"ba"] <- 5
# thinningX[1,1,"hc"] <- 4
# thinningX[1,1,"fractionswitch"] <- 0
# thinningX[1,1,"dens_postthin"] <- -999
# thinningX[1,1,"Ac"] <- -999
# 
# thinningX[1,2,"yos"] <- 25
# thinningX[1,2,"siteID"] <- 10001
# thinningX[1,2,"layer"] <- 2
# thinningX[1,2,"h"] <- 9
# thinningX[1,2,"dbh"] <- 14
# thinningX[1,2,"ba"] <- 6
# thinningX[1,2,"hc"] <- 5
# thinningX[1,2,"fractionswitch"] <- 0
# thinningX[1,2,"dens_postthin"] <- -999
# thinningX[1,2,"Ac"] <- -999
# 
# thinningX[1,3,"yos"] <- 25
# thinningX[1,3,"siteID"] <- 10001
# thinningX[1,3,"layer"] <- 3
# thinningX[1,3,"h"] <- 10
# thinningX[1,3,"dbh"] <- 15
# thinningX[1,3,"ba"] <- 4
# thinningX[1,3,"hc"] <- 2
# thinningX[1,3,"fractionswitch"] <- 0
# thinningX[1,3,"dens_postthin"] <- -999
# thinningX[1,3,"Ac"] <- -999
# thinningX[1,, ]

thinningX[1,1:3,"yos"] <- 5
thinningX[1,1:3,"siteID"] <- 10001
thinningX[1,1:3,"layer"] <- 1
thinningX[1,1:3,"h"] <- 1.31
thinningX[1,1:3,"dbh"] <- 0.5
thinningX[1,1:3,"ba"] <- 0.0431969/3
thinningX[1,1:3,"hc"] <- 0.2
thinningX[1,1:3,"fractionswitch"] <- 0
thinningX[1,1:3,"dens_postthin"] <- -999
thinningX[1,1:3,"Ac"] <- -999
# 
# thinningX[1,2,"yos"] <- 25
# thinningX[1,2,"siteID"] <- 10001
# thinningX[1,2,"layer"] <- 2
# thinningX[1,2,"h"] <- 9
# thinningX[1,2,"dbh"] <- 14
# thinningX[1,2,"ba"] <- 6
# thinningX[1,2,"hc"] <- 5
# thinningX[1,2,"fractionswitch"] <- 0
# thinningX[1,2,"dens_postthin"] <- -999
# thinningX[1,2,"Ac"] <- -999
# 
# thinningX[1,3,"yos"] <- 25
# thinningX[1,3,"siteID"] <- 10001
# thinningX[1,3,"layer"] <- 3
# thinningX[1,3,"h"] <- 10
# thinningX[1,3,"dbh"] <- 15
# thinningX[1,3,"ba"] <- 4
# thinningX[1,3,"hc"] <- 2
# thinningX[1,3,"fractionswitch"] <- 0
# thinningX[1,3,"dens_postthin"] <- -999
# thinningX[1,3,"Ac"] <- -999
thinningX[1,, ]

thinningX[1,1:3, ]

multiInitVarX[1,, ] 

#?InitMultiSite

# hm. in the thinning/init year, hc is 0, in the next, it equals height (i.e. no crown)
# try using some input for hc

# thinningX[1,1, "hc"] <- 2
# thinningX[1,2, "hc"] <- 3
# thinningX[1,3, "hc"] <- 4

thinningX[1,,"dens_postthin"] <- NA # instead of 0
#thinningX[1:2,,"Ac"] <- 0.007
thinningX[1:2,,"Ac"]

thinningX[2,,] <- thinningX[1,,]

# Try setting Hc & Ac to NA (internal calculation)
thinningX[1:2,,"hc"] <- NA
thinningX[1:2,,"Ac"] <- NA
#thinningX[1:2,,"Ac"] <- 0.0007133873


thinningX[1,,]
thinningX[2,,]



nYears <- 100
initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), 
                         siteInfo=as.matrix(siteInfoX), 
                         multiInitVar=multiInitVarX, 
                         mortMod = 1.,
                         multiThin=thinningX,
                         multiNthin=c(3,3,3,0,0),
                         defaultThin = 0.,
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)



initPrebas$multiInitVar[1,,]

str(initPrebas)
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
initPrebas_working <- initPrebas
save(initPrebas_working, harvlim_working, file="data/initprebas_trun_working")
harvlim_working<- harvlim
trun <- regionPrebas(initPrebas, HarvLim=harvlim)

#save(initPrebas, harvlim, file="data/prebas_initviathin_demo_francesco.RData")

trun$multiInitVar[1,,]



mout <- trun$multiOut
plot_site(1) #
plot_site(2)
#plot_site(3)
#plot_site(4)
#initPrebas$multiInitVar[1,,]



###########

#mout[1,29:40,"D",,1]
#mout[1,29:40,"Hc_base",,1]
#mout[1,29:40,"V",,1]
round(mout[1,1:14,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "age"),1,1], 4)
varNames

mout[1, 1:14,,1,1]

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
