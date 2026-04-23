# PREBAS TEST RUNS: INITIATE STAND VIA THINNING MATRIX
# problem: in previously 'bare land' stands, the stand initiation via the thinning matrix fails/is very short-lived.
# in stands that have been growing prior to the introduction via 'thinning', everything seems to work ok, if Hc is given
# to me, this looks like an issue with hc / ac being somehow connected to pre-thinning values that the thinning matrix can't fully override

# default thinnings switched off so they don't interfere

.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)

source("r/functions.R") # for plotting

# loading inputs
#save(pin_gapf, siteInfoX_gapf, CO2tran, VPDtran, Preciptran, TAirtran, PARtran, file="data/input_initviathinruns_v0.1.Rdata")
load("data/input_initviathinruns_v0.1.Rdata")

# transect weather data (provided manually by francesco)

#load("data/weatherTran.rda")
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


# just 5 sites for testing; origin: gapfilled NFI plots from resonate CS, Kokemäenjoki
pint<- pin_gapf[1:30,]
siteInfoX <- siteInfoX_gapf[1:5,]




# create multiInitVar
nSites <- pint[, length(unique(id))]
maxNlayers <- 6

multiInitVarX <- (array(NA, dim=c(nSites, 7, maxNlayers) , dimnames = list(site=c(1:nSites), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c(1:maxNlayers))))

# fill multiInitVar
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

# # note: regionprebas cannot automatically initiate stands if there are also sites with init values as of now.
# site-wide NAs only work when all sites are all NA
multiInitVarX[1,1, ] <- 0 #spec //gets converted to 1 in InitMultiSite
multiInitVarX[1,2, ] <- 0 #age // gets converted to 1 in InitMultiSite
multiInitVarX[1,3, ] <- 0 #h // NA leads to error if not all vars of all sites are NA
multiInitVarX[1,4, ] <- 0 #dbh
multiInitVarX[1,5, ] <- 0 #ba
multiInitVarX[1,6, ] <- 0 # hc needs to be set to 0, otherwise InitMultiSite's hc estimation fails with h=0
multiInitVarX[1,7, ] <- NA # ac

# species can't be inserted via thinning matrix, so set this here (and deviate from 123 order)
multiInitVarX[1,1, 1] <- 3 #spec
multiInitVarX[1,1, 2] <- 2 #spec
multiInitVarX[1,1, 3] <- 1 #spec


#### THINNINGS FOR STAND INITIATION ####
#thinning(nSites,maxThin,10)
thinningX <- array(0, dim=c(nSites, 3, 10), dimnames = list(site=c(1:nSites), thinningnum=c(1:3), vars=c("yos", "siteID", "layer", "h", "dbh", "ba", "hc", "fractionswitch", "dens_postthin", "Ac"))
)

# A matrix with thinnig inputs. Rows correspond to a thinning event. Column 1 year from the start of the simulation; column 2 is siteID; column 3 layer where thinnings are carried out; column 4 to 7 stand variables (H, D, B, Hc); column 8 parameter that indicates if the stand variables (column 4:7) are provided as fraction of the actual model outputs (value=1 means that fraction is used); column 9 is the stand density after thinning if its value is not -999; colum 10 is Sapwood area of average tree at crown base (m2) if its value is not -999 (see examples).
thinningX[1,,]

thinningX[1,1,"yos"] <- 30
thinningX[1,1,"siteID"] <- 10001
thinningX[1,1,"layer"] <- 1
thinningX[1,1,"h"] <- 8
thinningX[1,1,"dbh"] <- 12
thinningX[1,1,"ba"] <- 5
thinningX[1,1,"hc"] <- 4 #set something sensible for testing here, overwrite later if necessary
thinningX[1,1,"fractionswitch"] <- 0
thinningX[1,1,"dens_postthin"] <- -999
thinningX[1,1,"Ac"] <- 0.007

thinningX[1,2,"yos"] <- 30
thinningX[1,2,"siteID"] <- 10001
thinningX[1,2,"layer"] <- 2
thinningX[1,2,"h"] <- 9
thinningX[1,2,"dbh"] <- 14
thinningX[1,2,"ba"] <- 6
thinningX[1,2,"hc"] <- 5
thinningX[1,2,"fractionswitch"] <- 0
thinningX[1,2,"dens_postthin"] <- -999
thinningX[1,2,"Ac"] <- 0.007

thinningX[1,3,"yos"] <- 30
thinningX[1,3,"siteID"] <- 10001
thinningX[1,3,"layer"] <- 3
thinningX[1,3,"h"] <- 10
thinningX[1,3,"dbh"] <- 15
thinningX[1,3,"ba"] <- 4
thinningX[1,3,"hc"] <- 5
thinningX[1,3,"fractionswitch"] <- 0
thinningX[1,3,"dens_postthin"] <- -999
thinningX[1,3,"Ac"] <- 0.007
thinningX[1,, ]
#?InitMultiSite

# hm. in the thinning/init year, hc is 0, in the next, it equals height (i.e. no crown)
# try using some input for hc (above)


thinningX[1,,"dens_postthin"] <- NA # instead of 0


# Try setting Hc & Ac to NA (i.e. switch to internal calculation)
#xxx
#thinningX[1:2,,"Ac"] <- -999
#thinningX[1:2,,"hc"] <- -999


# test same thinning within an existing/growing stand (not bare land)
thinningX[2,,] <- thinningX[1,,]

thinningX[1,,]
thinningX[2,,]

nYears <- 100
initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), 
                         siteInfo=as.matrix(siteInfoX), 
                         multiInitVar=multiInitVarX, 
                         mortMod = 0.,
                         multiThin=thinningX,
                         multiNthin=c(3,3,3,0,0),
                         defaultThin = 0.,
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)


# checking what InitMultiSite has converted input to
initPrebas$multiInitVar[1,,]
initPrebas$multiInitVar[2,,]
initPrebas$multiInitVar[3,,]
initPrebas$multiInitVar[4,,]
initPrebas$multiInitVar[5,,]

# same for thinning
initPrebas$thinning[1,, ]
initPrebas$thinning[2,, ]
initPrebas$thinning[3,, ]

initPrebas$siteInfo[1,2] <- 1 # first climID changed to 2, for whatever reason. without matching data, set to 1


trun <- regionPrebas(initPrebas, HarvLim=harvlim)

mout <- trun$multiOut



########################
#### run until here ####
########################


plot_site(1) 
round(mout[1,20:40,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort"),1,1], 4) #layer 1 only, but same picture in all layers...
# with hc specified and ac set to NA in thinning input: Ac calculation fails (NaN) no volumes etc, hc = h /Lc=0 in year after 'thinning'. No h or dbh growth in the next 3 years, ba declines a bit, then everything disappears. Same picture without Hc given.

round(mout[1,29:40,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort"),1,1], 4) #layer 1 only, but same picture in all layers...
round(mout[1,20:40,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "W_croot", "Wbranch", "WfineRoots", "wf_STKG"),1,1], 4)
round(mout[1,29:40,,1,1], 4)



plot_site(2)
round(mout[2,20:40,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort", "W_croot", "Wbranch", "WfineRoots", "wf_STKG"),1,1], 4)
varNames
# with hc specified and ac set to NA in thinning input: works as intended. If Hc isn't specified: remains at pre-thinning value (here > total h as in thinnings)


##############
# Now with Ac set to 0.007 (line 129)

plot_site(1) 
round(mout[1,20:40,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort"),1,1], 4)
# with hc specified and ac set to 0.007 in thinning input: all seems ok, then everything disappears after 4 years .
plot_site(2)
round(mout[2,20:40,c("H", "D", "BA", "V",  "Hc_base", "Ac", "Vmort"),1,1], 4)
# with hc specified and ac set to 0.007 in thinning input: works as intended.






plot_site(3)
plot_site(4)

initPrebas$multiInitVar[1,,]



###########
#write.csv(mout[1, 29:35,,1,1], file="data/initviathin_shortlived.demo_v1.csv")






