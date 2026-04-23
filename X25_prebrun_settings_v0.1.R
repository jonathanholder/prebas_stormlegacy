#### SETTINGS ####
nrepl <- 1# replication factor; splits each plot into nrepl subplots with identical init and thinmat treatment; aim: internalise variation due to randomised mgmt (btw runs --> plot level)
runs <- 1 # vector, non N!!!
addinf <- "_nomreact_7re5ru_dynharvtest1_dharv0.9" # lead with "_"
doplot <- T # plot summaries (source multirun_disteffectplot_v0.9.1_sourceversion.R )
clim.resample <- F
dist_x_1.5 <- F  #switch to increase dist intensity by 50% (multiply distvol...)
protectedareas = T #switch to exclude plots within protected areas from mgmt
simperiod_98.2097 = T #changes climate data and harvlims from 1991-2090 (resonate wp2 harmonisation across case studies) to 1998-2097 (real init/storm timing)
# PARAMETERS
# NEW FOR PAPER 1
cutarealimits = F
harvlimscaler <- 1
dynharvlim <- 0.8 # dynamic harvest limit: 0 = off/recorded harvests constant after 2020; >0 & <10 share of increment of previous 10 year to be harvested


addinf <- "_nomreact_7re5ru_dynharvtest1_dharv0.9" # lead with "_"
