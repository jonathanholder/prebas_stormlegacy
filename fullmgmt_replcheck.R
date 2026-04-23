.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths()))
libpath <- .libPaths()[1]
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
library(tidyr)

# plotting and summary functions
source("r/functions.R")

#### SETTINGS ####

#pout_dist0_pharv0_mgmt.reg.none1-3_cc.cutarea2_run20.Rdata
# use run for site number
nrepl <- 7
runs <- 1:5 # runs, integer vector; need to be present in both scenarios
#runs <- c(2,4,5,7:9)
# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
#mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
mgmtx1 <- "reg.updt.full" # mgmt regime options: "reg.none1-3", "none"
#mgmtx1 <- "reg.updt.none1-2" # mgmt regime options: "reg.none1-3", "none"
#addinf1 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_mgmtno12_7repl5runs"
addinf1 <- "_mgmtfull_7repl5runs2"

dist_x_1.5 <- F
harvprio.thresh <- 10

# checking if corresponding prebas out exists
runx <- 1
trunname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
file.exists(paste0("data/prebasout/pout_", trunname, ".Rdata"))



##### SINGLE RUN CHECKING ####
runx <- 1
distx1 <- 1
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))


mout<- moutxx

startyear=1992
distyear=1994
nsites <- dim(mout)[1]
nyears <- dim(mout)[2]
nrepl<- nsites/2616

sites <- 1:nsites

years <- startyear:(startyear+nyears-1)

load("data/plotareas_v0.1.rData") #areasx
plotarea<- areasx[1]/nrepl

cdt<- data.table(siteid=rep(1:nsites, nyears), year=rep(startyear:(startyear+nyears-1), nsites), dist=NA, harv=NA, abgbmass=NA)  

#vmean=apply(moutxx[,,"V",,1], 2, sum, na.rm=T)/dim(moutxx)[1]

v<- data.table(apply(moutxx[,,"V",,1], 1:2, sum, na.rm=T))
colnames(v) <- paste(startyear:(startyear+nyears-1))

vlong<- data.table(gather(v, key=year, vol, 1:nyears, factor_key=TRUE))
setkey(vlong, siteid, year)

# testsite <- 8776
# vlong[siteid==testsite, plot(vol~year)





biomass_dt<- data.table(apply(moutxx[,,"Wstem",,1], 1:2, sum, na.rm=T))
colnames(biomass_dt) <- paste(startyear:(startyear+nyears-1))
biomass_dt[, siteid:=1:nsites]
biomass_dt_l<- data.table(gather(biomass_dt, key=year, value=biom_abg, 1:nyears, factor_key=TRUE))
setkey(biomass_dt_l, siteid, year)


harv_dt<- data.table(apply(moutxx[,,"Wstem",,2], 1:2, sum, na.rm=T))
colnames(harv_dt) <- paste(startyear:(startyear+nyears-1))
harv_dt[, siteid:=1:nsites]
harv_dt_l<- data.table(gather(harv_dt, key=year, value=harv_biom, 1:nyears, factor_key=TRUE))
setkey(harv_dt_l, siteid, year)

dt_out<- biomass_dt_l[harv_dt_l,]
dt_out[, range(harv_biom)]

dt_out[, harv_share:=ifelse(harv_biom>0 & biom_abg>0, harv_biom/(biom_abg+harv_biom), 0)] # thinning: if there are removals and still something standing
dt_out[, harv_share:=ifelse(harv_biom>0 & biom_abg==0, 1, harv_share)] # cc: if there are removals on nothing remaining, harv_share=1

#ok, so now to the disturbance

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")
av_gf[, vkilled_tot:=max(vkilled_tot), by=id]

killedv <- c(av_ps[layer==1, V_killedstorm], av_gf[layer==1, vkilled_tot])
# killedv[38]
# av_ps[layer==1 & id==38, V_killedstorm]
# 
# rep(killedv, each=nrepl)
# dt_out
# 

dt_out[year==distyear, dist_vol:=rep(killedv, each=nrepl)]

# need v to get share (just biomasses)
vol_dt<- data.table(apply(moutxx[,,"V",,2], 1:2, sum, na.rm=T))
colnames(vol_dt) <- paste(startyear:(startyear+nyears-1))
vol_dt[, siteid:=1:nsites]
vol_dt_l<- data.table(gather(vol_dt, key=year, value=vol, 1:nyears, factor_key=TRUE))
setkey(vol_dt_l, siteid, year)

dt_out2<- dt_out[vol_dt_l,]

dt_out2[year==distyear, dist_share:=ifelse(vol>0, dist_vol/vol, 0)]







dt_out2[year==1994, ][1:100,]


sxx<- site_exprepl(38)
dt_out2[year==1994 & siteid%in%sxx,]

plot_site(265)

mout[265,,"V",1,1]
mout[265,,"V",1,2]
## cc in year 1??

siteorderxx[265,]
siteorderxx[264,]
## --265 AFTER 264 in yos1, but 265 gets harvested, while 264 doesn't?? shouldn't be possible with identical values....


dt_out[, range(harv_share)]
dt_out[harv_share>0, hist(harv_share)]

testsite=999
plot(dt_out[siteid==testsite, biom_abg]~c(1:100))
points(dt_out[siteid==testsite, harv_biom]~c(1:100), col="red")


dt_out[harv_share>0,]
dt_out[, range(harv_share)]

mout[1,,31,1,2]

mout[1,, "Wstem",1,1]
mout[1,, "Wstem",1,2]
# 
#  testsite <- 4322
#  biomass_dt_l[siteid==testsite, plot(biom_abg~year)]
# 
#  
#  






range(v)
st <- Sys.time()
for(sitex in sites){
  
  cdt[siteid==sitex, stemvol:=]
  
}
Sys.time()-st



cdt[year==yearx & siteid==sitex,]



mout[]
vmeans <- data.table(year=1998:2097, vmean=apply(moutxx[,,"V",,1], 2, sum, na.rm=T)/dim(moutxx)[1])





mout[]

length(startyear:(startyear+nyears))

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