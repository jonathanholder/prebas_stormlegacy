library(data.table)
library(ggplot2)
library(ggpubr)
#distx <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.updt.none1-2" # mgmt regime:
#mgmtx1 <- "reg.none1-2" # mgmt regime:
# "reg.none1-3" = default management starting in yos 4 (i.e. after disturbance)
#runs <- 19:20 # runs, integer vector
addinf1 <- "_repl5test"#"_fxba2_nodistrerun"
regrowfact <- 0.5

distx1=0
runx=1
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

plot(totharvxx)
lines(harvlimxx, col="blue")
cutareasxx

nodist_tot50 <- sum(moutxx[,100,"V",,1])*820/1e6
nodist_tot100 <- sum(moutxx[,50,"V",,1])*820/1e6

dist_tot100<- sum(moutxx[,100,"V",,1])*820/1e6
dist_tot50<- sum(moutxx[,50,"V",,1])*820/1e6

nodist_tot50
nodist_tot100

dist_tot100
dist_tot50



mout <- moutxx

plot_site(3)


mout_nod<- moutxx


# 
# distx1=1
# #
# runx=1
# for(runx in 1:10){
# runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
# load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

siteorderxx[1:107,3]%in%sites_harvprio_10m3 # yes, all 106 >10m3 disturbed sites at top

moutxx[sites_harvprio_10m3, 2:3, 30, 1, 1] # check rduction
sum(moutxx[sites_harvprio_10m3, 3, 30, 1, 1]==0) #only 22/106 clearcut?
moutxx[sites_harvprio_10m3, 3, "age", 1, 1]


sum(moutxx[sites_harvprio_10m3, 3, 30, 1, 1]==0) #only 22/106 clearcut?
sum(moutxx[sites_harvprio_10m3, 3, "age", 1, 1]==0)+
sum(moutxx[sites_harvprio_10m3, 4, "age", 1, 1]==0)+
sum(moutxx[sites_harvprio_10m3, 5, "age", 1, 1]==0)


#106 prioritised sites (dist>10m3)

salvccs<- which(moutxx[sites_harvprio_10m3, 3:5, "age", 1, 1]==0, arr.ind = T)
length(moutxx[sites_harvprio_10m3, 3:5, 1, 1, 1][salvccs])


which(moutxx[sites_harvprio_10m3, 3:5, "age", 1, 1]==0)


 salvccx<- which(moutxx[sites_harvprio_10m3, 5, "V", 1, 1]==0)
 hist(moutxx[sites_harvprio_10m3, 1, "D", 1, 1][salvccx])
 hist(moutxx[sites_harvprio_10m3, 1, "D", 1, 1][-salvccx])

 moutxx[sites_harvprio_10m3, 1, "D", 1:6, 1]

 
 
# 88 clearcuts

nosalvcc <- which(moutxx[sites_harvprio_10m3, 6, "V", 1:3, 1]>0)
nosalvcc_ids<- moutxx[sites_harvprio_10m3, 2, 1,, 1][nosalvcc]

nosalvcc_ids2 <- ifelse(nosalvcc_ids>10000, nosalvcc_ids-10000+1681, nosalvcc_ids)
nosalvcc_ids3 <- unique(nosalvcc_ids2)
length(nosalvcc_ids3) # sums up correctly

v_noscc_postsalv<- rowSums(moutxx[nosalvcc_ids3, 6, "V", 1:3, 1])
v_noscc_presalv<- rowSums(moutxx[nosalvcc_ids3, 2, "V", 1:3, 1])
v_noscc_presalv-v_noscc_postsalv
vkilledps<- av_ps[id%in%nosalvcc_ids3, max(V_killedstorm), by=id]
vkilledgf<- av_gf[id%in%nosalvcc_ids3, max(vkilled_tot), by=id]

vkilled_all<- rbind(vkilledps, vkilledgf)

plot((v_noscc_postsalv-v_noscc_presalv)~vkilled_all$V1) #plotting 'growth' between yos2 (pre-disturbance) and yos6 (post-salvage-logging) against vkilled
# interpretation: positive growth: no thinning.
# negative: likely thinning, if disturbancer not too intensive (e.g. rightmost point)

88/106 # 83% cc
4/106 # 4% thin
# 13% no salvage logging




mout[nosalvcc_ids3, 1,"D", 1:3, 1] # sums up correctly
mout[nosalvcc_ids3, 1,"H", 1:3, 1] # sums up correctly
mout[nosalvcc_ids3, 1,"age", 1:3, 1] # sums up correctly



hist(mout[nosalvcc_ids3, 1,"D", 1:3, 1])
hist(mout[salvcc, 1,"D", 1:3, 1])

mean(mout[nosalvcc_ids3, 1,"D", 1:3, 1])


d_nosalv<- as.vector(mout[nosalvcc_ids3, 1,"D", 1:3, 1])
d_nosalv <- d_nosalv[d_nosalv>0]

d_salv<- as.vector(mout[salvccs, 1,"D", 1:3, 1])
d_salv <- d_salv[d_salv>0]


hist(d_nosalv)
hist(d_salv)


mout[nosalvcc_ids3, 1, "D", ,1]

mout[salvcc, 1, "D", ,1]
mout[salvcc, 1:20, "D", 1,1][33,]





mean(mout[salvcc, 1,"D", 1:3, 1])

mean(mout[salvcc, 1,"D", 1:3, 1])





salvccs<- which(moutxx[sites_harvprio_10m3, 3:5, "age", 1, 1]==0, arr.ind = T)
length(moutxx[sites_harvprio_10m3, 3:5, 1, 1, 1][salvccs])





salvcc<- which(moutxx[sites_harvprio_10m3, 3, "V", 1, 1]==0)
print(paste("Run ", runx))
print(paste("n of salvage clear cuts:", length(salvcc)))
print(paste0("harvests from salvcc sites: ", round(sum(moutxx[sites_harvprio_10m3, 3, "VroundWood", , 1][salvcc])*1621/1e6,2), " million m3"))
print(paste0("harvests from non-cc salvage sites: ", round(sum(moutxx[sites_harvprio_10m3, 3, "VroundWood", , 1][-salvcc])*1621/1e6,2), " million m3"))
}


salvcc2<- which(moutxx[sites_harvprio_10m3, 3, "V", 1, 1]==0)









moutxx[sites_harvprio_10m3, 2, "age", 1, 1][salvcc]
moutxx[sites_harvprio_10m3, 2, "age", 1, 1][-salvcc]

length(moutxx[sites_harvprio_10m3, 2, "age", 1, 1][salvcc])
length(moutxx[sites_harvprio_10m3, 2, "age", 1, 1][-salvcc])




moutxx[sites_harvprio_10m3, 2, "D", 1, 1][salvcc]
moutxx[sites_harvprio_10m3, 2, "D", 1, 1][-salvcc]

hist(moutxx[sites_harvprio_10m3, 2, "D", 1, 1][salvcc])
hist(moutxx[sites_harvprio_10m3, 2, "D", 1, 1][-salvcc])

hist(moutxx[sites_harvprio_10m3, 2, "species", 1, 1][salvcc])
hist(moutxx[sites_harvprio_10m3, 2, "species", 1, 1][-salvcc])

hist(moutxx[sites_harvprio_10m3, 2, "age", 1, 1][salvcc])
hist(moutxx[sites_harvprio_10m3, 2, "age", 1, 1][-salvcc])

moutxx[sites_harvprio_10m3, 2, "V", 1, 1][salvcc]

# sites_harvprio_10m3[1]: no cc; age 70 might be an obstacle
moutxx[sites_harvprio_10m3[1], 3, "D", , 1]
moutxx[sites_harvprio_10m3[1], 3, "age", , 1]

# sites_harvprio_10m3 6:14 not clearcut
moutxx[sites_harvprio_10m3[6:14], 3, "BA", , 1] #layer 1 dominant in most cases, stick to that now
moutxx[sites_harvprio_10m3[6:14], 3, "age",1 , 1]
moutxx[sites_harvprio_10m3[6:14], 3, "D", 1, 1] # low D could hinder cc

moutxx[sites_harvprio_10m3, 3, "D", 1, 1] # low D could hinder cc


sum(moutxx[sites_harvprio_10m3, 3, "V", 1, 1]==0)# low D could hinder cc

moutxx[sites_harvprio_10m3, 3, "V", 1, 1]/moutxx[sites_harvprio_10m3, 2, "V", 1, 1]# low D could hinder cc
sum(moutxx[sites_harvprio_10m3, 3, 37, 1, 1]>0)




moutxx[sites_harvprio_10m3, 2, 37, 1, 1]



# just clearcuts, no thinnings as reaction??



moutxx[sites_harvprio_10m3, 2, "D", 1, 1][salvcc]
moutxx[sites_harvprio_10m3, 2, "D", 1, 1][-salvcc]



hist(moutxx[sites_harvprio_10m3, 2, "age", 1, 1][-salvcc])
hist(moutxx[sites_harvprio_10m3, 2, "age", 1, 1][-salvcc])



moutxx[sites_harvprio_10m3, 2, "v", 1, 1]
apply(moutxx[sites_harvprio_10m3, , "V",, 1], 2, sum)
sum(moutxx[sites_harvprio_10m3, 2, "V",, 1])/length(sites_harvprio_10m3)
(sum(moutxx[sites_harvprio_10m3, 3, "V",, 1])-sum(moutxx[sites_harvprio_10m3, 2, "V",, 1]))/length(sites_harvprio_10m3)
sum(moutxx[sites_harvprio_10m3, 3, "VroundWood",, 1])/length(sites_harvprio_10m3)










moutxx[sites_harvprio_10m3, 3, 7, 1, 1]
