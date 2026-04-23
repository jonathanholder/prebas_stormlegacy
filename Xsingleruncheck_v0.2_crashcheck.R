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
# use run for site number
nrepl <- 7
runs <- 5 # runs, integer vector; need to be present in both scenarios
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
addinf1 <- "_re3ru5_salvlshare0.23_harvprio.thres4"

#resmeet_distbau_5runs_run5.Rdata
dist_x_1.5 <- F
harvprio.thresh <- 10

# checking if corresponding prebas out exists
runx <- 5
trunname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
#pout_dist1_pharv0_mgmt.reg.updt.full_fixsoT_mgmtfull_7repl3runs_so.update_run3.Rdata

file.exists(paste0("data/prebasout/pout_", trunname, ".Rdata"))

addinfx <- "_acc.pharv0" #addinf1# "_d1_salvT_fixso"



#### SINGLE RUN CHECKING ####
runx <- 5
distx1 <- 1
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))



av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")
av_gf[, vkilled_tot:=max(vkilled_tot), by=id]


setkey(av_gf, id, layer)
setkey(av_ps, id, layer)

distids <- c(av_ps[V_killedstorm>0, unique(id)], av_gf[vkilled_tot>0, unique(id)])
distv <- c(av_ps[V_killedstorm>0 & layer==1, V_killedstorm], av_gf[vkilled_tot>0 & layer==1, vkilled_tot])

disttab<- data.table(id=distids, distv=distv)
#fwrite(disttab, file="data/disttab_v0.1.csv")


#### SINGLE RUN CHECKING ####
runx <- 5
distx1 <- 1
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))



#
# any(is.na(moutxx[,, "V", , 1]))
#sites_dist

# totharvxx[3]-harvlimxx[3]
#
#15   18   20   27   32   38   45   57   62   70   74   80   82   88  108  130  150  154  157  158  159  160  161  165  170  175  187  196  198
#[30]  199  200  201  202  203  204  205  206  207  208  209  210  213  214  215  216  217  219  221  222  224  225  226  227  228  229  230  232  234
#[59]  237  247  251  252  256  267  286  288  289  291  292  294  295  296  297  298  299  300
plot(totharvxx)
lines(harvlimxx, col="red")

totharvxx[3]-harvlimxx[3,]

# overshoot of 1752037



cutareasxx[1:10,]

source("r/functions.R")



disttab[1:100]
setorder(disttab, -distv, id)



# get and expand harvprio ids
hprio_sites<- disttab[1:54, id]
nrepl=5
hprio_sites2<- c(sapply(hprio_sites, site_exprepl))


moutxx[hprio_sites2, 4, 30, 1,1] # looks like ~80% are considered for mgmt reaction, rest probably over harvlim. note: some differences within plot replications towards the end of conducted extended mgmt reaction..

# harvests from these:
sum(moutxx[hprio_sites2, 3, 37, ,1])*1621/5/1e6
harvlimxx[3]/1e6

# close.





# get and expand ids where only salvlog in narrow sense should be performed

ids_salv_all<- disttab[distv>=4, id]
ids_salvonly <- ids_salv_all[55:length(ids_salv_all)]
nrepl=5
ids_salvonly2<- c(sapply(ids_salvonly, site_exprepl))
sum(moutxx[ids_salvonly2, 3, 37, ,1])*1621/5/1e6

12.8 + 1.8 








siteorderxx[1:(55*5),3]

hprio_sites2

sum(moutxx[hprio_sites2, 3, 37, ,1])*2621/5/1e6
mean(moutxx[hprio_sites2, 3, 37, 1,1])
hist(moutxx[hprio_sites2, 3, 37, 1,1]>0)
hist(moutxx[hprio_sites2, 3, 37, 1,1]>0)


sum(moutxx[hprio_sites2, 3, 37, ,1])*1621/5/1e6


ids_salv_all<- disttab[distv>=4, id]
ids_salvonly <- ids_salv_all[55:length(ids_salv_all)]
nrepl=5
ids_salvonly2<- c(sapply(ids_salvonly, site_exprepl))






hprio_sites<- disttab[55:, id]
nrepl=5
hprio_sites2<- c(sapply(hprio_sites, site_exprepl))


dim(moutxx)
siteorderxx[1:100,3]





av_ps[id==15, hist(distv, breaks=300)]
disttab[distv>=10, ]

## checking deadwood against dist vol 

# low disturbance (all left in stand)
ids_lowd<- disttab[distv>0 & distv<10, id]
nrepl=7
ids_lowd_xp<- c(sapply(ids_lowd, site_exprepl))


deadw_perplot<- rowSums(moutxx[ids_lowd_xp, 3, 8, , 1])
deadw_perplot_pre<- rowSums(moutxx[ids_lowd_xp, 2, 8, , 1])

mean(deadw_perplot)
mean(deadw_perplot_pre)

disttab[distv>0 & distv<10, mean(distv)]
hist(deadw_perplot)
lowpredeadw<- which(deadw_perplot_pre<10)

mean(deadw_perplot[lowpredeadw]) # 2.255346
disttab[distv>0 & distv<10, mean(distv)] # 2.176776
# ok, close enough. some pre-existing deadwood can be expected.


# same for high dist intensity (90% collected)


ids_hid<- disttab[distv>=10, id]
nrepl=7
ids_hid_xp<- c(sapply(ids_hid, site_exprepl))


deadw_perplot<- rowSums(moutxx[ids_hid_xp, 3, 8, , 1])
deadw_perplot_pre<- rowSums(moutxx[ids_hid_xp, 2, 8, , 1])



deadw_perplot<- rowSums(moutxx[ids_hid_xp, 3, 8, , 1])
deadw_perplot_pre<- rowSums(moutxx[ids_hid_xp, 2, 8, , 1])


mean(deadw_perplot)
mean(deadw_perplot_pre)

mean(deadw_perplot-deadw_perplot_pre)# 3.5 m3/ha 'new' deadwood
disttab[distv>=10, mean(distv)*0.1] # 2.7;  disturbed V * 0.1 (left as harv residues)

# seems reasonable as well. first-year salvage logging adds something to deadwood -- or does it?

deadw_perplot_corr<- deadw_perplot-deadw_perplot_pre

disttab[distv>=10, distv]

repl1<- seq(0, length(ids_hid)*nrepl, nrepl)

plot(deadw_perplot_corr[repl1]~disttab[distv>=10, distv])

# hm. there should be some deadwood in a stand with damvol=100

disttab[distv==100, ]

moutxx[site_exprepl(410), 3, 8, ,1]
moutxx[site_exprepl(957), 3, 8, ,1]


plot_site(site_exprepl(410)[1], moutxx)
site_exprepl(100)
moutxx[site_exprepl(410)[1], 2,30,,1]
## !! attention: V < vkilled!

load(paste0("data/thinmat_dists_v0.4_psgf_rgrfact0.5.Rdata"))
range(thinmat_dists_v0.4_psgf[,4:6,6])

# --> ok, this leads to negative relative BA thinning. not a good idea, who knows what that leads to.

blow0ba<- which(thinmat_dists_v0.4_psgf[,4:6,6]<0, arr.ind = T)

hist((thinmat_dists_v0.4_psgf[,,6]))
thinmat_dists_v0.4_psgf[,,6] <- pmax(0, (thinmat_dists_v0.4_psgf[,,6]))

hist((thinmat_dists_v0.4_psgf[,,6]))

disttab[id==808, ]
thinmat_dists_v0.4_psgf[808,,]
thinmat_dists_v0.4_psgf[410,,]
disttab[id==410,]

siteorderxx[,2]


plot_site(site_exprepl(808)[1], moutxx)
moutxx[site_exprepl(808)[1], , "D", , 1]
moutxx[site_exprepl(808)[1], , 8, , 1]

moutxx[site_exprepl(808)[1], 1:3, 30, , 1]


disttab[distv>=10, mean(distv)*0.1]
hist(deadw_perplot)
lowpredeadw<- which(deadw_perplot_pre<10)

plot(deadw_perplot_corr[repl1]~disttab[distv>=10, distv])

library(ggplot2)
ggplot()+
  geom_text(aes(y=deadw_perplot_corr[repl1], x= disttab[distv>=10, distv], label=disttab[distv>=10, id] ))+
  geom_abline(intercept=0, slope=0.1, col="lightgreen")+
  geom_abline(intercept=0, slope=0.15, col="darkgreen")

# intention: pharv_dist = 0.9, i.e. 10% of disturbed volume should go to deadwood. looks more like 0.15.
# check thinmat
thinmat_dists_v0.4_psgf[900,,]
# huh? pharv_trees=1, should be 0.9



mean(deadw_perplot[lowpredeadw])
disttab[distv>=10, mean(distv)*0.1]

moutxx[399,, 8, 1, 1]
moutxx[399,, 30, 1, 1]





mout <- moutxx
testsite <-  2399
x<- site_exprepl(testsite)
disttab[id==testsite,]


mout[x[1], 3, 37,,1] # harvests in yos 3
mout[x[1], 3, 30,,2]*0.9 # should equal killed trees *0.9
mout[x[1], 3, 30,,2] # killed trees total
mout[x[1], 2, 30,,1] # previous year V 
mout[x[1], 3, 30,,1] # previous year V 
mout[x[1], 4, 30,,2] # previous year V 


mout[x[1], 4, 30,,1] # previous year V 

1.94481+ 0.5466445+ 4.91980 + 17.50329


mout[x[1:7], 3, 8,,1]# dist year deadwood
mout[x[1], , 8,,1]

mout[x[1], 3, 8,,1]

mout[x[1], 3, 37,,1] # harvests in yos 3

plot_site(x[1])
# plot_site(x[2])
# plot_site(x[3])
# plot_site(x[4])
# plot_site(x[5])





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



# totharvxx[3]-harvlimxx[3]
#
#15   18   20   27   32   38   45   57   62   70   74   80   82   88  108  130  150  154  157  158  159  160  161  165  170  175  187  196  198
#[30]  199  200  201  202  203  204  205  206  207  208  209  210  213  214  215  216  217  219  221  222  224  225  226  227  228  229  230  232  234
#[59]  237  247  251  252  256  267  286  288  289  291  292  294  295  296  297  298  299  300
plot(totharvxx)
lines(harvlimxx, col="red")


cutareasxx[1:10,]

source("r/functions.R")

mout <- moutxx
x<- site_exprepl(130)
x
plot_site(x[1])
plot_site(x[2])
plot_site(x[3])
plot_site(x[4])
plot_site(x[5])

mout[x[1], 3, 37,,1]
mout[x[1], 3, 30,,2]*0.9
mout[x[1], 3, 30,,2]
mout[x[1], 2, 30,,1]
mout[x[1], 3, 8,,1]
mout[x[1], , 8,,1]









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
