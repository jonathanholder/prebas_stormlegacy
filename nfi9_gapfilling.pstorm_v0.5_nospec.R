.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]

source("r/removals_kokem_from.stats.R")
library(ggthemes)
library(ggspatial)
library(ggplot2)
library(Rprebasso)
library(concaveman)
library(units)
library(terra)
library(numform)
library(stringr)
library(ggpubr)




# read storm inventory data (Mikko's pre-processing)
dat <- fread("data/resonate-case-inputs-and-storm.txt")


#### DATA PREPARATION ####




# create plot ID
# check nrows etc.
dat[, dummyid:=paste(x, y)]
nrow(dat)/dat[, length(unique(dummyid))]
# 1717 plots with 6 layers each
dat[, id:=rep(1:1717, each=6)]



# easy-to-use var names (additional)
#dat[, Species:=ifelse(is.na(Species), 0, Species)]

dat[, spec:=Species]
dat[, h:=Hpredicted_rf]
dat[, d:=D]
dat[, ba:=BA]
dat[, layer:=Layer]
dat[, age:=Age]

dat[, layerstat:=ifelse(Layer<4, "focus", "secondary")]

setnames(dat, c("D", "BA", "Layer", "Age"), c("D_orig", "BA_orig", "Layer_orig", "Age_orig"), skip_absent=TRUE)
# note: sf needs unique (case-insensitive) col names to write a gpkg...
# keeping these for later checks

# remove NAs
dat[is.na(Species), Species:=0]
dat[is.na(h), h:=0]
dat[is.na(d), d:=0]
dat[is.na(ba), ba:=0]
dat[is.na(spec), spec:=0]
dat[spec==0, age:=0]

dat[, year:=as.numeric(str_sub(pvm,-2,-1))+1900]

# NFI9 kaid: can actually be concatenated from first four cols of pstorm inventory
#nfix1$kaid
dat[c(1,7,13,19),1:4]
# kuv_lohmuo kuv_lohy kuv_lohx kuv_koeala
# region _ lat _ lon _ plot/subplot
# slots: X_XXX_XXX_XX
#install.packages("numform")

# create kaid elements with correct padding with zeroes
dat[, id1:=kuv_lohmuo]
dat[, id2:=f_pad_zero(kuv_lohy, width = 3, pad.char = "0")]
dat[, id3:=f_pad_zero(kuv_lohx, width = 3, pad.char = "0")]
dat[, id4:=f_pad_zero(kuv_koeala, width = 2, pad.char = "0")]

# aand combine
dat[, kaid:=paste(id1, id2, id3, id4, sep="_")]
#dat$kaid

# pstorm_ids <- st_as_sf(dat, coords=c("x", "y"))
# 
# st_write(pstorm_ids, dsn="data/pstorm_idsadded_v0.1.gpkg", driver="GPKG")
# st_write(aoi_concave_bfd2, dsn="data/aoi_concave_bfd6km.gpkg", driver="GPKG")



#### EXCLUDE PLOTS IN S-W ARCHIPELAGO ####

# convert dat to sf for use in qgis
# to delineate preliminary AOI
pstorm_sf<- st_as_sf(dat[layer==1,], coords=c("x", "y"), crs=3067)

# directly using this confuses concaveman for some reason, so just use it to get the ids to exclude in qgis

plotexclude <- data.table(st_read("data/pstormnfi_plotstoexclude_marked.gpkg"))
ids.to.exclude <- plotexclude[exclude_archipelago==1, id]
dat <- dat[!id%in%ids.to.exclude, ]
pstorm_sf <- pstorm_sf[!pstorm_sf$id%in%ids.to.exclude,]

#st_crs(pstorm_sf)


#### READ NFI9 ####

nfi9<- data.table(read.delim2("/projappl/project_2000994/snow-wind-reanalysis/data/vmi9_kuv.dat", sep=" "))
nfi9_sf <- st_as_sf(nfi9, coords=c("ikoonim", "pkoonim"))
st_crs(nfi9_sf) <- 2393#4326

# coordinates/CRS fo pstorm inventory unclear, offset of ~3km
# --> use nfi9 coords, those seem accurate (land/water/infrastructure plots checked)
nfi9coords<- nfi9[, .(kaid, ikoonim, pkoonim)]
names(nfi9coords) <- c("kaid", "x_nfi9", "y_nfi9")
nfi9coords2 <- unique(nfi9coords)



dat<- merge(x=dat, y=nfi9coords2, by="kaid", all.x=T, all.y=F)
nrow(dat)/6
pstorm_sf2<- st_as_sf(dat[layer==1,], coords=c("x_nfi9", "y_nfi9"), crs=2393)

#plot(pstorm_sf2)

#st_write(nfi9_sf, dsn="data/nfi9.gpkg")
# within borders, so roughly ok:
# p <- ggplot()+ 
#   geom_sf(data=fi2) +
#   geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#   coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
#   annotation_scale(location = "bl", width_hint = 0.5)+
#   geom_sf(data=nfi9_sf, col="lightblue", alpha=0.2, shape=3)+
#   geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, col="darkred")
# 
# p


#### CREATE AOI #### 
# convex hull
aoi_ch<- st_convex_hull(st_union(pstorm_sf)) #too big

# concave hull
#install.packages("concaveman")
#aoi_concave<- concaveman(pstorm_sf, concavity=2.5)
aoi_concave2<- concaveman(pstorm_sf, concavity=2) ## USING THIS FOR NOW
aoi_concave1.5<- concaveman(pstorm_sf, concavity=1.5)
aoi_concave1.2<- concaveman(pstorm_sf, concavity=1.2)

#aoi_concave_bfd <- st_buffer(aoi_concave, dist=6000)
aoi_concave_bfd2 <- st_buffer(aoi_concave2, dist=6000)
aoi_concave_bfd1.5<- st_buffer(aoi_concave1.5, dist=6000)
aoi_concave_bfd1.2<- st_buffer(aoi_concave1.2, dist=6000)


p <- ggplot()+ 
  geom_sf(data=fi2) +
  geom_sf(data=aoi_ch, col="darkblue", fill=NA) +
  # geom_sf(data=aoi_concave, col="darkred", fill=NA) +
  #geom_sf(data=aoi_concave_bfd, col="pink", fill=NA) +
  geom_sf(data=aoi_concave_bfd2, col="purple", fill=NA) +
  geom_sf(data=aoi_concave_bfd1.5, col="green", fill=NA) +
  geom_sf(data=aoi_concave_bfd1.2, col="red", fill=NA) +
  
  geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, col="darkred")

p

# concavity=2 seems most reasonable, tight, but not following all 'cavities'
st_write(aoi_concave_bfd2, dsn="data/aoi_concave_bfd2.gpkg", driver="GPKG")



# shape seems reasonable, but should still have a buffer, perhaps half of the grid size/distance? otherwise, the density of nfi plots is increased (if aoi border is at last considered nfi plot)
# nfi grid: 6km, but apparently only every other's used in post-storm inv (12km)


#### GAPFILLING ####
# concept:
# buffer of ~8 clusters around each NFI plot to be added
# from pstorm data: 
### calculate fraction of disturbed stands for each species and development class
### calculate mean disturbed V / total BA (scaling) for species and devclass
# for each NFI9 plot to be aded: 
### use fraction (spec/devclass) as probability that a stand is disturbed
### apply mean disturbed V / total BA


dat[V_killedstorm>0, ][1:6,]

dat[, ba, by=kaid][1:36]

#dat[layer1, ]

### what needs to be done before the whole matching stuff?
# addnfi plots: dominant species, devclass, ba.
## do the whole subsetting before continuing (hop to #subdone)





# clip NFI9 to AOI
# ATTENTION: TRANSFORMATION MIGHT BE AN ISSUE!!
# 2923 --> 3067
nfi9_sf2 <- st_transform(nfi9_sf, st_crs(aoi_concave_bfd2))
nfi9aoi <- st_filter(nfi9_sf2, aoi_concave_bfd2)

#### FURTHER FILTERING OF NFI9: PERMANENT PLOTS, CENTRE STANDS, KAID... ####

# only use stand (kuvio) = 1; stand within which the plot centre lies
nfix1<- nfi9aoi[nfi9aoi$kuvio==1, ]



# the pstorm nfi seems to sample only at a 12*12km grid (instead of the 6*6 grid of the regular nfi) / Update: these are the permanent plots
# this should be apparent in the kaid structure; basically filter out every second id in n/s and e/w directions.
# check this externally in qgis

# --> systematic naming of ids, just use only even kuv_lohy and kuv_lohx values

nfi9aoi_12kmgrid <- subset(nfi9aoi, lohx%%2==0 & lohy%%2==0)
nrow(nfi9aoi)
nrow(nfi9aoi_12kmgrid)
nfixx1 <- nfi9aoi_12kmgrid

# convert to dt yet again to simplify things

########################
# Re-establish n9 here
#####################
n9 <- data.table(nfixx1)

n9[, year:=as.numeric(str_sub(pvm,-2,-1))+1900]
unique(n9$year)


ps <- dat
kaids_in_ps<- ps[, kaid]

nrow(n9)
n9ss<- n9[kuvio==1 & !kaid%in%kaids_in_ps] # remove non-focus stands an the plots already in the pstorm inventory
nrow(n9ss)
#n9ss_sf <- st_as_sf(n9ss)

n9ss2 <- n9ss[maaluo==1,]


#### ... CONTINUING GAPFILLING ####
#subdone

# add easy-to-readkey variables
nrow(n9ss2)
n9ss2[, domspec:=paaplaji]
n9ss2[, devclass:=kehluo]
n9ss2[, ba_tot:=kuvppa]

## Simplify species (adapted from Mikko's pre-processing)
## move to a better place, now here just to get dist gapfilling going
n9ss2[domspec %in% c(3:10, paste("B", 0:9, sep="")), domspec:=3]
n9ss2[domspec %in% c("A1", "A2", "A3", "A8"), domspec:=1]
n9ss2[domspec %in% c("A4", "A5", "A6", "A7", "A9", "A0"), domspec:=2]

n9ss2[, domspec:=as.numeric(domspec)]

# now using only dominant species ba for disturbed vol scaling
# so add that to n9
# from mikko's pre-processing:
# get focus cohort 
#PPA = c(rep(kuvppa-ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3), 
#rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory

n9ss2[, focuscohort_ba:= kuvppa-ifelse(is.na(j2ppa), 0, j2ppa)] # ba of focus cohort (if add cohort, subtract that)
# attention: this means that if the secondary cohort is 'responsible' for the damage, the damaged volume is still scaled to the focus cohort ba!!

n9ss2[, maxdevclass.cohort_ba:= 999]# to overwrite for development
# n9ss2[, maxdevclass.cohort_ba:= ifelse(is.na(j2kehluo) | is.na(j2ppa), kuvppa, 99)] # if either j2kehluo or j2ppa are na, use total ba for focus cohort ba
n9ss2[, hist(maxdevclass.cohort_ba)]
n9ss2[, maxdevclass.cohort_ba]
nrow(n9ss2[maxdevclass.cohort_ba==99,])
nrow(n9ss2[maxdevclass.cohort_ba==999,])

n9ss2[, maxdevclass.cohort_ba:= ifelse(kehluo>j2kehluo, kuvppa-ifelse(is.na(j2ppa), 0, j2ppa), maxdevclass.cohort_ba)]# if fiocus cohort is of higher devclass, subtract secondary ba from total ba, otherwise leave as is
nrow(n9ss2[maxdevclass.cohort_ba==99,])
n9ss2[, hist(maxdevclass.cohort_ba)]
n9ss2[, sum(is.na(maxdevclass.cohort_ba))]

n9ss2[, maxdevclass.cohort_ba:= ifelse(kehluo<j2kehluo, j2ppa, maxdevclass.cohort_ba)]# if fiocus cohort is of lower devclass, directly take secondary ba, otherwise leave as is

nrow(n9ss2[maxdevclass.cohort_ba==99,])
n9ss2[maxdevclass.cohort_ba==99, .(kehluo, j2kehluo)]
#one stand left where two identical devclasses are present

n9ss2[, maxdevclass.cohort_ba:= ifelse(kehluo==j2kehluo, kuvppa, maxdevclass.cohort_ba)]# if focus cohort and secondary are in the same devclass, use total, otherwise leave as is #rare, one occasion

n9ss2[, maxdevclass.cohort_ba:= ifelse(is.na(j2kehluo) | is.na(j2ppa), kuvppa, 99)] # if either j2kehluo or j2ppa are na, use total ba for focus cohort ba



n9ss2[, focuscohort_domspecshare:=paaplajios/10] # share of main spec (paaplaji) within focus cohort
n9ss2[, focuscohort_domspecba:=focuscohort_domspecshare*ba_tot] # ba of dominant spec in focus cohort

# add vars for gap filling (to ease merging later on)
# n9ss2$gapf_v_per_ba_dam <- 0
# n9ss2$gapf_distprob <- 0
# n9ss2$gapf_distsampled <- 0
# n9ss2$gapf_vkilled <- 0



n9 <- n9ss2
n9[, maxdevclass:=max(kehluo, j2kehluo, na.rm=T), by=kaid]
table(n9[, maxdevclass])


n9[, seedshelter:=ifelse(j2kehluo>kehluo, T, F)]

n9[, clusterid:=paste(lohmuo, lohx, lohy, sep="_")] # !!! includes lohmuo 1&2 (sampling regions)
n9sf <- st_as_sf(n9)
#crs(n9sf) 








ps
ps[, clusterid:=paste(kuv_lohmuo,kuv_lohx, kuv_lohy, sep="_")]
pssf <-  transform(st_as_sf(ps, coords=c("x_nfi9", "y_nfi9"), crs=2393), st_crs(n9sf))

# first: check in qgis that the clusters are now really matching
st_write(n9sf, dsn="data/nfi9_subset_gapfilldist_pre.gpkg", driver="GPKG", delete_dsn=T)
st_write(pssf, dsn="data/pstorm_nfi9coords_gapfilldist_pre.gpkg", driver="GPKG", delete_dsn=T)

# to save computing time: calculate centroids of clusters, always use complete cluster variables to get pstorm stuff?

n9_clusterids <- n9[, unique(clusterid)]
clidX <- n9_clusterids[99]


for(clidX in n9_clusterids){
  centrX <- st_centroid(st_union(n9sf[n9sf$clusterid==clidX, ]))
  #  centrX$clusterid <- clidX
  if(clidX==n9_clusterids[1]){
    cluster_centroids <- centrX}
  else{
    cluster_centroids <- c(cluster_centroids, centrX)
    
  }
}

cc1 <- data.frame(cluster_centroids)
cc1$clusterid <- n9_clusterids
cc2 <- st_as_sf(cc1)
plot(cc2)

st_write(cc2, dsn="data/nfi9_clustercentroids_v0.1.gpkg", driver="GPKG", delete_dsn=T)

##### double-checked in qgis, all centroids are reasonable, and the pstorm plots are now alligned with the nfi plots in the cluster pattern.

cluster_bfd<- st_buffer(cc2, 20000) # aim: select closest 8 clusters; theoretical distance between diagnoal plots ~17km, to the second closest in ordinal directions 24, so 20 should be fine

#plot(cluster_bfd)

st_crs(pssf)
pssf<- st_transform(pssf, st_crs(n9sf)) #ps still in 2393
psinbuf<- st_intersects(cluster_bfd, pssf)
str(psinbuf)


#################################
#### GAPFILLING DISTURBANCES ####
#### START LOOP #################
#################################



##############
# CHECKING v1.0

clusterx <- 255
psinbuf[clusterx]

clusterx <- 1
psinbuf[clusterx]

psinbuf


pssf




##############




# # #ghostdist
# kaidcheck<- n9[devclass==3 & gapf_vkilled>0, kaid][23]
# n9[kaid==kaidcheck, clusterid]
# which(cluster_bfd$clusterid==n9[kaid==kaidcheck, clusterid])
# ps[, DevClass:=devclass]
# # end #ghostdist


for(clusterx in 1:nrow(cluster_bfd)){
  #for(clusterx in 1:3){
  #clusterx <- 255 # checking devclass3 dist #ghostdist 
   #clusterx <- 213 # checking devclass3 dist #ghostdist 
  
  clusteridx<- cluster_bfd[clusterx, ]$clusterid
  print(paste("starting cluster", clusteridx))
  s <- Sys.time()
  
  psinbuf[clusterx]
  
  # print(ggplot()+
  #   geom_sf(data=cluster_bfd[clusterx,], aes(col="cluster_bfd"))+
  #   geom_sf(data=pssf[psinbuf[[clusterx]],], aes(col="plots_sel"))+
  #   ggtitle(paste0("cluster id: ", clusteridx)))
  
  # works.
  
  # testkaids_pssf<- unique(unlist(pssf[psinbuf[[clusterx]], "kaid"]))
  # testkaids_ps<- unique(ps[psinbuf[[clusterx]], "kaid"])
  # consistent, directly use dt for covenience and speed
  # NOTE: if something is changed in either one, the other one needs to be updated
  
  
  
  psx1<- ps[psinbuf[[clusterx]], ]
  
  
  #psx1[layer==1, Species]
  #psx1[layer==1, DevClass]
  #psx1[layer==1, V_killedstorm, by=.(Species, DevClass)]
  #psx1[layer==4, V_killedstorm, by=.(Species, DevClass)] secondary stand: later...
  
  # # #ghostdist
  # psx1[layer==1, .(V_killedstorm, DevClass)]
  # psx1[layer==1, mean(V_killedstorm), by=DevClass]
  # psx1[layer==4, mean(V_killedstorm), by=DevClass]
  # 
  # 
  # psx1[layer==1, .(V_killedstorm, DevClass)] #devclass 2 in plot 2
  # psx1[layer==4, .(V_killedstorm, DevClass)] #devclass 8 in plot 2
  # # NOTE: this also works the other way around; if fthe ocus cohort has damage-inducing devclass, the secondary cohort gets assigned that as well. 
  # 
  # 
  # psx1[layer==1, mean(V_killedstorm), by=DevClass]
  # psx1[layer==4, mean(V_killedstorm), by=DevClass]
  # 
  # # ok, this should explain the problem with low devclasses getting assigned vkilled:
  # # a low devclass gets assigned vkilled because in ps, the secondary stand (seed trees, devclass 7+8) leads to stand-level vkilled being present, which 'spreads' to low devclasses.
  # # as these devclasses 7+8 are very few in ps, the damage probability is mostly 1...
  # 
  # # solution: only use higher devclass here??
  # 
  # 
psx1[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
psx1[layerstat=="focus", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
 psx1[layerstat=="secondary", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
  # 
  # 
  # psx2x<- psx1[cohort_damaffected==T, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=DevClass]# a bit awkward, >=0 is total number, difficult to get otherwise; note: this considers stand-level V_killedstorm in all three layers of the larger devclass cohort, but as it's a ratio, that's fine.
  # 
  # 

  
  # END #ghostdist
  
  # share of disturbed plots per spec/devclass
 # psx2<- psx1[layer==1, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=DevClass]# a bit awkward, >=0 is total number, difficult to get otherwise
  # replace: 
  psx2<- psx1[cohort_damaffected==T, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=DevClass]# a bit awkward, >=0 is total number, difficult to get otherwise; note: this considers stand-level V_killedstorm in all three layers of the larger devclass cohort, but as it's a ratio, that's fine.
  
  
  setnames(psx2, "V1", "gapf_distprob", skip_absent=TRUE)
  psx2
  
  #psx1[DevClass==6, V_killedstorm]
  
  
  #psx1[layer==1, mean(V_killedstorm[V_killedstorm>0]), by=.(Species, DevClass)]$V1# mean damaged volume (of damaged plots only) per ba (to scale V to BA in additional plots
  
#  psx2$gapf_v_per_ba_dam <- psx1[layer==1, ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]$V1# mean damaged volume (of damaged plots only) per ba (to scale V to BA in additional plots
  
  ## UPDATE: conversion of the above: 
  psx2$gapf_v_per_ba_dam <- psx1[cohort_damaffected==T, ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]$V1# mean damaged volume (of damaged plots only) per ba (to scale V to BA in additional plots)
  # note: this now uses the larger cohort (cohort_damaffected==T); all three layers in that, but as it's the same for all layers, that doesn't matter
  
  #psx1[DevClass==8,]
  
  
  
  
  
  
  
  
  
  #HERE 5/4/23
  # interesting plot/cluster: 3 
  
  
  
  
  
  
  
  
  
  
  
  
  # psx1[cohort_damaffected==T, ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]
  # psx2
  # 
  # psx1[DevClass==6, .(V_killedstorm, BA_layer_tot)]
  # 
  
  # 
  # psx1[cohort_damaffected==T, ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]$V1
  # psx1[cohort_damaffected==T, .(V_killedstorm, BA_layer_tot), by=DevClass]
  # 
  # 
  
  
  
  # simplification: only layer 1 considered, i.e. all damage assumed to have ocurred here. But: layer1 should be the dominant one (ba-wise) in the focus cohort. Height not a good indicator, as that is modelled from identical dbhs...
  #UPDATE: switching to total 'layer' ba (layer here indicating cohort/ prebas layers 1:3, i.e. the total ba of the focus cohort the development class refers to)
  
  
  
  
  ## attention: take into account that there might not be all spec/devclass combinations in the bufferselected ps data
  
  ## for the current clusterid:
  # - assign a damage probability and potential dam vol per ba to each point in the cluster based in spec and devclass
  
  # ### jump, directly to n9
  # n9[clusterid==clusteridx, ]
  # n9_clustx <- n9[clusterid==clusteridx, ] # subset plots of focus cluster
  # 
  # n9_clustx2 <- merge(x=n9_clustx, y=psx2, by.x=c("domspec", "devclass"), by.y=c("Species", "DevClass"), all.x=T, all.y=F) #add distprob and v_per_ba_dam
  # 
  # #n9_clustx2$gapf
  # 
  # n9_clustx2[is.na(gapf_distprob), gapf_distprob:=0]
  # n9_clustx2[, gapf_distsampled:=sample(c(0:1), size=1, replace=T, prob=c(1-gapf_distprob, gapf_distprob)), by=kaid] # sample 0/1 (dist/nodist) based on distprob
  # n9_clustx2[, gapf_vkilled:=gapf_distsampled*focuscohort_domspecba*gapf_v_per_ba_dam]
  # 
  # n9_clustx2
  # n9[clusterid==clusteridx, gapf_distprob:=0]
  # n9[clusterid==clusteridx, gapf_v_per_ba_dam:=0]
  # n9[clusterid==clusteridx, gapf_distsampled:=0]
  # n9[clusterid==clusteridx, gapf_vkilled:=0]
  # ### /jump, directly to n9
  
  
  ### directly to n9
  
  #n9[clusterid==clusteridx, ]
  #n9_clustx <- n9[clusterid==clusteridx, ] # subset plots of focus cluster
  
 # n9_clustx2 <- merge(x=n9[clusterid==clusteridx, ], y=psx2, by.x=c("devclass"), by.y=c("maxdevclass"), all.x=T, all.y=F) #add distprob and v_per_ba_dam
  
  
  n9_clustx3<- n9[clusterid==clusteridx, ]
  n9_clustx3[, withinclusterorder:=1:nrow(n9_clustx3)]
  
  ####
  ####
  setnames(psx2, "DevClass", "maxdevclass")
  setkey(n9_clustx3, maxdevclass)
  setkey(psx2, maxdevclass)
  n9_clustx4 <- psx2[n9_clustx3,]
  #small[big, on = .(id)]
  
  

#   
# ndummy <- data.table(maxdevclass=c(5,6,5,5,7,8,4,3,1,2), id=c(1:10))
# pdummy <- data.table(devclass=c(5,6,7,8), value=c(.5,.6,.7,.8))
# setkey(pdummy, devclass)
# setkey(ndummy, maxdevclass)
# 
#  ndummy[pdummy, ] 
#   
#  pdummy[ndummy] 
#  
#   
  
  
  
  #psx2[,DevClass]
  
 # setnames(n9_clustx2, c("gapf_v_per_ba_dam", "gapf_distprob.y"),  c("gapf_v_per_ba_dam", "gapf_distprob"), skip_absent=T)
  #setnames(n9_clustx4, c("i.gapf_v_per_ba_dam", "i.gapf_distprob"),  c("gapf_v_per_ba_dam", "gapf_distprob"), skip_absent=T)
  
  n9_clustx4[, gapf_distsampled:=ifelse(is.na(gapf_distprob), 0, sample(c(0:1), size=1, replace=T, prob=c(1-gapf_distprob, gapf_distprob))), by=kaid] # sample 0/1 (dist/nodist) based on distprob
  # n9_clustx4[, gapf_vkilled:=gapf_distsampled*focuscohort_ba*gapf_v_per_ba_dam] #
  n9_clustx4[, gapf_vkilled:=gapf_distsampled*maxdevclass.cohort_ba*gapf_v_per_ba_dam] # replacement to use the 'damage-inducing' cohort's ba
  # single variable transfer, didn't find a proper way to merge (and not crash R)
  
  # 
  # # #ghostdist
  # ps[V_killedstorm>20 & V_killedstorm<25,]
  # ps[clusterid=="1_44_42",]
  # ps[kaid=="1_042_044_16",]
  # 
  # 
  # 
  # # end #ghostdist
  #n9_clustx4[, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled)]
  
  
  
  nrow(n9[clusterid==clusteridx,])
  n9[clusterid==clusteridx,]
  
  setkey(n9_clustx4, withinclusterorder)
  
  n9[clusterid==clusteridx, gapf_distprob:=n9_clustx4[, gapf_distprob]]
  n9[clusterid==clusteridx, gapf_v_per_ba_dam:=n9_clustx4[, gapf_v_per_ba_dam]]
  n9[clusterid==clusteridx, gapf_distsampled:=n9_clustx4[, gapf_distsampled]]
  n9[clusterid==clusteridx, gapf_vkilled:=n9_clustx4[, gapf_vkilled]]
  
  n9[clusterid==clusteridx, ]
  print(paste0("cluster ", clusteridx, " done, time elapsed: ",  Sys.time()-s))
  
 # n9_clustx4[, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled, ba_tot, paaplaji)]
 # n9[clusterid==clusteridx, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled, ba_tot, paaplaji)]
  
}


########################
#### plan: END LOOP ####
########################


## works for first iteration, then fails. problem is likely that tmerge introduces somevariable.x and  somevariable.y in the first iteration
# just rename cols?
n9[gapf_vkilled==Inf, gapf_vkilled:=0]
n9[is.na(gapf_distprob), gapf_distprob:=0]



gapf_by_dclass <- n9[, mean(gapf_distprob, na.rm=T), by=maxdevclass]
setnames(gapf_by_dclass, "V1", "mean_distprob")

gapf_by_dclass$n_tot <- n9[, length(gapf_distprob>=0), by=maxdevclass]$V1
gapf_by_dclass$mean_vkilled <- n9[, mean(gapf_vkilled, na.rm=T), by=maxdevclass]$V1

gapf_by_dclass[order(maxdevclass)]



ps[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]


ps_by_dclass<- ps[, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=maxdevclass]
setkey(ps_by_dclass, maxdevclass)

ps_by_dclass$n_tot<- ps[, sum(V_killedstorm>=0)/6, by=maxdevclass][,2]
ps_by_dclass$n_dist<- ps[, sum(V_killedstorm>0)/6, by=maxdevclass][,2]


ps_by_dclass
ps_by_dclass[, sum(n_tot)] #checking reference/total number of stands, ok


ps_by_dclass$mean_distvol<- ps[, mean(V_killedstorm), by=maxdevclass][,2]

# checking
ps_by_dclass
gapf_by_dclass[order(maxdevclass)]
# damage probabilities match well, deviations mainly in devlasses 7+8, where there are only few observations.
# but damaged volumes deviate:
### lower numbers in general can be expected, as gapfilled plots are often on the border of the study area or in less-disturbed areas (gaps)
### but damaged vol in gapfilled plots is higher in.devclass 6 than 5, while it is the other way around in the pstorm data

# could this be because the mean of the gapfilled plots is based on the mean of the disturbed plots
ps_by_dclass$mean_distvol2<- ps[V_killedstorm>0, mean(V_killedstorm), by=maxdevclass][,2]
gapf_by_dclass$mean_vkilled2 <- n9[gapf_vkilled>0, mean(gapf_vkilled, na.rm=T), by=maxdevclass]$V1
n9[gapf_vkilled>0, mean(gapf_vkilled, na.rm=T), by=maxdevclass]

ps_by_dclass
gapf_by_dclass[order(maxdevclass)]


n9[, sum(gapf_vkilled, na.rm=T)]
ps[layer==1, sum(V_killedstorm)]

gapf_by_dclass[order(maxdevclass)]

#### END 18/4/23 ###
# questionable if using the maxdevclass's ba improves stuff, or if there's still something weird going on

n9[, plot(maxdevclass.cohort_ba~focuscohort_ba)]

n9[, mean(focuscohort_ba), by=maxdevclass]
n9[, mean(maxdevclass.cohort_ba, na.rm=T), by=maxdevclass]



ps[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
ps[layerstat=="focus", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
ps[layerstat=="secondary", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
ps[cohort_damaffected==T, mean(BA_layer_tot), by=DevClass]# a bit awkward, >=0 is total number, difficult to get otherwise; note: this considers stand-level V_killedstorm in all three layers of the larger devclass cohort, but as it's a ratio, that's fine.

n9[, hist(gapf_v_per_ba_dam*kuvppa*gapf_distsampled, breaks=40, xlim=range(0:30))]
n9[, hist(gapf_vkilled)]

ps[, hist(V_killedstorm, breaks=300, xlim=range(0:30))]

plot(n9[, gapf_v_per_ba_dam*kuvppa*gapf_distsampled]~n9[, gapf_vkilled])
abline(0,1)

#### ATTENTION: THE FOLLOWING SHOULD (roughly) CORRESPOND!
# check where that deviation comes from
n9[, mean(gapf_v_per_ba_dam*kuvppa*gapf_distsampled, na.rm=T)]
n9[, mean(gapf_vkilled, na.rm=T)]



# problem lies somewhere in maxdevclass_ba, that produces a lot of nas
n9[, sum(is.na(maxdevclass.cohort_ba))]
n9[, sum(is.na(kuvppa))]

?hist






ps[, mean(BA_layer_tot), by=maxdevclass

n9[distclass=gapf_distprob


n9[gapf_vkilled==Inf, gapf_vkilled:=0]

n9[is.na(gapf_distprob), gapf_distprob:=0]
n9[, mean(gapf_distprob, na.rm=T), by=devclass]
n9_damprob<- n9[, mean(gapf_distprob, na.rm=T), by=devclass]

ps_damprob<- ps[layer==1, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=DevClass]# approximate, only layer 1, i.e. not considering damage-'inducing' secondary stands



n9[, mean(gapf_distprob, na.rm=T), by=maxdevclass]
n9[maxdevclass==1, .(devclass, maxdevclass, kehluo, j2kehluo, seedshelter, gapf_distprob)]



n9[, maxdevclass:=max(kehluo, j2kehluo, na.rm=T), by=kaid]
table(n9[, maxdevclass])


n9[, seedshelter:=ifelse(j2kehluo>kehluo, T, F)]
n9_damprob<- n9[, mean(gapf_distprob, na.rm=T), by=maxdevclass]

n9_damprob

n9[seedshelter==T, .(devclass, maxdevclass, kehluo, j2kehluo, seedshelter)]


n9[, mean(gapf_vkilled), ]
ps[layer==1, mean(V_killedstorm)]

n9[, devclass:=DevClass]


vdam<- n9[order(devclass, domspec), mean(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
ps_vdambydclass<- ps[layer==1 , mean(V_killedstorm, na.rm=T), by=.(devclass, Species)]
ps_vdam<- ps_vdambydclass[order(devclass, Species)]
vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("devclass", "Species"))
setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"), skip_absent=TRUE)






head(n9)

vdam<- n9[order(devclass, domspec), mean(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
ps_vdambydclass<- ps[layer==1 , mean(V_killedstorm, na.rm=T), by=.(devclass, Species)]
ps_vdam<- ps_vdambydclass[order(devclass, Species)]
vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("devclass", "Species"))
setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"), skip_absent=TRUE)






vdam
setnames(ps_vdam, c("devclass", "Species"), c("devclass", "domspec"), skip_absent=TRUE)

vdam_all2<- rbind(vdam, ps_vdam)

vdam_all2[, type:=c(rep("gapfilled", nrow(vdam)), rep("inventoried", nrow(ps_vdam)))]

ggplot(data=vdam_all2, aes(fill=as.factor(domspec), y=V1, x=devclass, col=type))+
  geom_bar(position="dodge", stat="identity")




# veeery little disturbance in gapfilled plots; still an NA/0 coding thing?

ps[, sum(is.na(V_killedstorm))]
n9[, sum(is.na(gapf_vkilled))]


ps[, sum(V_killedstorm), by=devclass, ]
n9[, sum(gapf_vkilled)]



vdam<- n9[order(devclass, domspec), sum(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
ps_vdambydclass<- ps[layer==1 , sum(V_killedstorm, na.rm=T), by=.(devclass, Species)]
ps_vdam<- ps_vdambydclass[order(devclass, Species)]
vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("devclass", "Species"))
setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"), skip_absent=TRUE)

setnames(ps_vdam, c("DevClass", "Species"), c("devclass", "domspec"), skip_absent=TRUE)

vdam_all2<- rbind(vdam, ps_vdam)

vdam_all2[, type:=c(rep("gapfilled", nrow(vdam)), rep("inventoried", nrow(ps_vdam)))]



ggplot(data=vdam_all2, aes(fill=as.factor(domspec), y=V1, x=devclass, col=type))+
  geom_bar(position="dodge", stat="identity")

setnames(ps, "DevClass", "devclass", skip_absent=TRUE)
ps[, vkilled:=V_killedstorm]


n9[, table(devclass)]
n9[, hist(devclass)]

ps[layer==1, table(devclass)]
ps[layer==1, hist(devclass)]


ab<- ps[layer==1 & vkilled>0, mean(vkilled), by=devclass ]
setnames(ab, "V1", "inventory", skip_absent=TRUE)
xy <- n9[gapf_vkilled>0, mean(gapf_vkilled), by=devclass ]
setnames(xy, "V1", "gapfilling", skip_absent=TRUE)


# Damaged vol in disturbed plots
xy <- n9[gapf_vkilled>0, mean(gapf_vkilled), by=devclass ]
ab<- ps[layer==1 & vkilled>0, mean(vkilled), by=devclass ]

vdam_ifdist2 <- rbind(ab, xy)
vdam_ifdist2$type <- c(rep("inventory", nrow(ab)), rep("gapfilling", nrow(xy)))

ggplot(vdam_ifdist2, aes(x=devclass, fill=type, y=V1))+
  geom_bar(position="dodge", stat="identity")+
  ggtitle("Damaged vol in disturbed plots")+
  ylab("damaged vol (m3/ha)")+
  xlab("stand development classes")

# share of disturbed plots

## gapfilled n9
gapfdam<- n9[gapf_vkilled>0, length(gapf_vkilled>0), by=devclass ]
gapfall <- n9[gapf_vkilled>=0, length(gapf_vkilled>=0), by=devclass ]

setkey(gapfall, devclass)
setkey(gapfdam, devclass)

gapfcomb <- gapfall[gapfdam, ]

setnames(gapfcomb, c("V1", "i.V1"), c("nallplots", "ndistplots"))
gapfcomb[, distshare:=ndistplots/nallplots]

## pstorm

pstormdam<- ps[layer==1 & vkilled>0, length(vkilled>0), by=devclass ]
pstormall <- ps[layer==1 & vkilled>=0, length(vkilled>=0), by=devclass ]

setkey(pstormall, devclass)
setkey(pstormdam, devclass)

pstormcomb <- pstormall[pstormdam, ]

setnames(pstormcomb, c("V1", "i.V1"), c("nallplots", "ndistplots"))
pstormcomb[, distshare:=ndistplots/nallplots]

pstormcomb[gapfcomb,]

# PROBLEM: there are disturbances in gapfilling devclasses 1&3 even though there are none in the pstorm data
# this shouldn't be happening, if there is no matching devclass/spec combination in pstorm, dam probability for gapfilling should be 0.
#  search: #ghostdist

distshares_both <- rbind(data.table(devclass=1:8, sharedamN_gapfilled=gapfcomb$distshare))





ggplot(vdam_ifdist2, aes(x=devclass, fill=type, y=V1))+
  geom_bar(position="dodge", stat="identity")+
  ggtitle("Damaged vol in disturbed plots")+
  ylab("damaged vol (m3/ha)")+
  xlab("stand development classes")





gapfdam[gapfall,]

nrow(n9[gapf_vkilled>0, ], length(by=devclass)
     
     length(n9[gapf_vkilled>0, unique(kaid)])
     
     
     xy <- n9[gapf_vkilled>0, length(gapf_vkilled>0), by=devclass ]
     ab<- ps[layer==1 & vkilled>0, length(vkilled>0), by=devclass ]
     
     vdam_ifdist2 <- rbind(ab, xy)
     vdam_ifdist2$type <- c(rep("inventory", nrow(ab)), rep("gapfilling", nrow(xy)))
     
     ggplot(vdam_ifdist2, aes(x=devclass, fill=type, y=V1))+
       geom_bar(position="dodge", stat="identity")+
       ggtitle("Damaged vol in disturbed plots")+
       ylab("damaged vol (m3/ha)")+
       xlab("stand development classes")
     
     
     
     
     ps[layer==1 & vkilled>0, mean(vkilled), by=.(devclass, spec) ]
     
     n9[gapf_vkilled>0, mean(gapf_vkilled), by=.(devclass, domspec) ]
     
     
     
     ######h HERE 4/4/23 #####
     
     
     
     
     
     # discrepancies, could stem from NA/0 differences
     
     n9[, gapf_vkilled, by=.(domspec, devclass)]
     ps[layer==1 , V_killedstorm, by=.(DevClass, Species)]
     n9[is.na(gapf_vkilled), gapf_vkilled:=0]
     
     
     vdam<- n9[order(devclass, domspec), mean(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
     ps_vdambydclass<- ps[layer==1 , mean(V_killedstorm, na.rm=T), by=.(DevClass, Species)]
     ps_vdam<- ps_vdambydclass[order(DevClass, Species)]
     vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("DevClass", "Species"))
     setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"))
     vdam_all
     
     
     
     
     vdam<- n9[order(devclass, domspec), sum(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
     ps_vdambydclass<- ps[layer==1 , sum(V_killedstorm, na.rm=T), by=.(DevClass, Species)]
     ps_vdam<- ps_vdambydclass[order(DevClass, Species)]
     vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("DevClass", "Species"))
     setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"))
     
     
     
     ##### HERE 31/3/23 ####
     # gapfilling in principle works, check overall results
     # note: different distribution of devclasses (quantify that!), so chweck by devclass (and spec)
     
     n9[is.na(gapf_vkilled), gapf_vkilled:=0]
     
     n9.gp.sf <- st_as_sf(n9)
     
     n9.gp.sf[n9.gp.sf$gapf_vkilled<=0,]
     
     n9
     
     
     
     thresh <- 0
     map_intensity_gapf <- ggplot()+ 
       coord_sf(crs = st_crs(3067)) +
       
       geom_sf(data=fi2, ) +
       geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
       geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
       geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
       geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled<=0,], aes( col="nodist_gapf"), shape=19, alpha=0.3)+
       geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=19, alpha=0.3)+
       
       #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
       annotation_scale(location = "bl", width_hint = 0.5)+
       # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
       #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
       #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
       
       
       xlim(185000, 500000) +
       ylim(6600000, 7050000)+
       scale_colour_manual(values=c(nodist="green", dist="magenta", nodist_gapf="cyan", dist_gapf="orange"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
       scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
       ylab("")+
       xlab("")+
       ggtitle("Post-storm inventory: disturbance intensity")+
       theme(legend.position="bottom", legend.direction="vertical")
     
     map_intensity_gapf
     
     ggsave(map_intensity_gapf, file="plots/map_distintens_gapf_v0.2.2.pdf", height=7, width=4.2)
     
     
     thresh <- 0
     map_intensity_gapf <- ggplot()+ 
       coord_sf(crs = st_crs(3067)) +
       
       geom_sf(data=fi2, ) +
       geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
       geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
       geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
       geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled<=0,], aes( col="nodist_gapf"), shape=16, alpha=0.3)+
       geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=16, alpha=0.3)+
       
       #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
       annotation_scale(location = "bl", width_hint = 0.5)+
       # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
       #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
       #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
       
       
       xlim(185000, 500000) +
       ylim(6600000, 7050000)+
       scale_colour_manual(values=c(nodist="green", dist="magenta", nodist_gapf="cyan", dist_gapf="orange"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
       scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
       ylab("")+
       xlab("")+
       ggtitle("Post-storm inventory: disturbance intensity")+
       theme(legend.position="bottom", legend.direction="vertical")
     
     map_intensity_gapf2
     
     ggsave(map_intensity_gapf2, file="plots/map_distintens_gapf_v0.2.3.pdf", height=7, width=4.2)
     
     
     
     # checking distributions of disturbances within species/devlasses
     
     ps[DevClass==6 & V_killedstorm<100, hist(V_killedstorm, breaks=18)]
     
     
     n9[devclass==6 & gapf_vkilled<100, hist( gapf_vkilled, breaks=18)]
     
     
     dclassx=6
     
     vkilled_gapf<- n9[devclass==dclassx & gapf_vkilled<50, gapf_vkilled]
     vkilled_ps <- ps[DevClass==dclassx & V_killedstorm<50 & layer==1, V_killedstorm]
     vkilled_all<- data.table(vkilled=c(vkilled_gapf, vkilled_ps), source=c(rep("gapf", length(vkilled_gapf)), rep("ps", length(vkilled_ps))))
     
     ggplot(data=vkilled_all, aes(x=vkilled, fill=source))+
       geom_density(position = "identity", alpha = 0.4)+
       ggtitle(paste0("DevClass: ", dclassx))
     
     #### HERE 3/4/23 #####
     # more undisturbed plots in n9, but that might be ok (plot selection...)
     
     n9[, mean(gapf_vkilled)]
     
     
     
     
     
     # map_intensity_gapf <- ggplot()+ 
     #   coord_sf(crs = st_crs(3067)) +
     #   
     #   geom_sf(data=fi2, ) +
     #   geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
     #   geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
     #   geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
     #   geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled<=0,], aes( col="nodist_gapf"), shape=17, alpha=0.3)+
     #   geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=17, alpha=0.3)+
     #   
     #   #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
     #   annotation_scale(location = "bl", width_hint = 0.5)+
     #   # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
     #   #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
     #   #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
     #   
     #   
     #   xlim(185000, 500000) +
     #   ylim(6600000, 7050000)+
     #   scale_colour_manual(values=c(nodist="green", dist="magenta", nodist_gapf="green", dist_gapf="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
     #   scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
     #   ylab("")+
     #   xlab("")+
     #   ggtitle("Post-storm inventory: disturbance intensity")+
     #   theme(legend.position="bottom", legend.direction="vertical")
     # 
     # map_intensity_gapf
     # 
     # ggsave(map_intensity, file="plots/map_distintens_gapf_v0.2.1.pdf", height=7, width=4.2)
     # 
     # 
     
     # thresh <- 0
     # map_intensity <- ggplot()+ 
     #   coord_sf(crs = st_crs(3067)) +
     #   
     #   geom_sf(data=fi2, ) +
     #   geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
     #   #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
     #   annotation_scale(location = "bl", width_hint = 0.5)+
     #   # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
     #   geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
     #   geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
     #   
     #   
     #   xlim(185000, 500000) +
     #   ylim(6600000, 7050000)+
     #   scale_colour_manual(values=c(nodist="green", dist="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance"))+
     #   scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
     #   ylab("")+
     #   xlab("")+
     #   ggtitle("Post-storm inventory: disturbance intensity")+
     #   theme(legend.position="bottom", legend.direction="vertical")
     # 
     # map_intensity
     # 
     # ggsave(map_intensity, file="plots/map_distintens_noaddplot_v0.1.pdf", height=7, width=4.2)
     
     
     
     
     
     
     
     
     
     ps[layer==1 , mean(V_killedstorm, na.rm=T), by=.(DevClass, Species)]
     hist(ps[layer==1 & V_killedstorm>0,V_killedstorm], breaks=300)
     hist(ps[layer==1 & V_killedstorm>0,V_killedstorm], breaks=300)
     hist(n9[gapf_vkilled>0, gapf_vkilled], breaks=45)
     
     
     hist(ps[layer==1 & V_killedstorm>0,V_killedstorm], breaks=300)
     hist(n9[gapf_vkilled>0, gapf_vkilled], breaks=45)
     
     
     
     
     table(n9$gapf_vkilled)
     
     
     infkaids<- n9[gapf_vkilled==Inf, kaid]
     n9[gapf_vkilled==Inf, gapf_viklled:=0]
     
     ########### HERE 30/3/22 ####
     # the following seems to crash r:
     ####n9[clusterid==clusteridx, ] <- n9_clustx2
     plot(n9sf[n9sf$kaid%in%infkaids,1])
     
     
     
     ################
     # in ps: used dominant species ba
     
     
     
     
     
     # from mikko's pre-processing:
     #PPA = c(rep(kuvppa-ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3), 
     #rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory
     
     n9domspec_ba:= kuvppa-ifelse(is.na(kuv_j2ppa), 0, j2ppa)
     
     n9_clustx2$kuvppa
     n9_clustx2$j2ppa
     
     
     
     rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory


n9_clustx2[, gapf_distsampled:=sum(distprob+1)]


n9_clustx2$distprob
n9_clustx2$gapf_distsampled


distprob=0.5
sample(c(0:1), size=1, replace=T, prob=c(1-distprob, distprob))

sample(0:100, 1, replace=T)

probx=0.9
collect = 0
for(i in 1:100){
  
  tf<- sample(c(0:1), size=1, replace=T, prob=c(1-probx, probx))
  collect=c(collect, tf)
}
sum(collect)


#creates a probability of 80% good watches an 20% effective watches.
sample (c('Good','Defective'), size=10, replace=T, prob=c(.80,.20))

"Good"      "Good"      "Good"      "Defective" "Good"      "Good"     
"Good"      "Good"      "Defective" "Good"


sample(x, size, replace = FALSE, prob = NULL)


sample(x, size, replace = FALSE, prob = NULL)



merge(d1, d2, by.x="a", by.y="b")


n9[kaid,]



#check that layer1 has highest ba (leaving secondary cohort aside):
ps[, max(ba), by=id]
ps[layer==1, ba, by=id]





x <- 3 
psx1[c((x*6+1):(x*6+6)), .(ba, BA_layer_rightbeforestorm, )]
psx1[, .(id, layer, ba, BA_orig, V_killedstorm, BA_layer_rightbeforestorm, BA_layer_tot, BA_standtot)][1:100, ]

# Problem: is BA pre- or post-storm? 
ps[V_killedstorm>20,.(id, layer, ba, BA_orig, V_killedstorm, BA_layer_rightbeforestorm, BA_layer_tot, BA_standtot)][1:100, ]

ps[BA_layer_rightbeforestorm>0, .(id, layer, ba, BA_orig, V_killedstorm, BA_layer_rightbeforestorm, BA_layer_tot, BA_standtot)][1:100]
# a bit unclear here. check with mikko. same for all layers

ps[BA_layer_rightbeforestorm>0, hist(V_killedstorm)]
ps[BA_layer_rightbeforestorm>0, sum(V_killedstorm==0)/sum(V_killedstorm>=0)]
# 78% with ba_rightbeforestorm don't have disturbances...

# additional issue: there seem to be duplicate stands (ids with 12 layers)

table(ps[,length(ba), by=id]$V1)
table(ps[,length(ba), by=kaid]$V1)
ps[,length(ba), by=kaid]$V1
table(ps[,length(ba), by=kaid]$V1)

ps[,length(ba), by=kaid]

ps[kaid=="2_050_046_08",]



#yes, indeed. looks to me like multiple stands within the plot.
# can't find any indicator for this in PS, so check corresponding nfi9 data

nfi9aoi[nfi9aoi$kaid=="2_050_046_08",] #3 stands/kuvio 1:3, so mikko hasn't limited himself to kuvio==1
# but how to select which is kuvio 1 in ps?

ps[kaid=="2_050_046_08",]

# well, doesn't actually matter, as they are identical:
ps[kaid=="2_050_046_08" & layer==1,][1,]==ps[kaid=="2_050_046_08" & layer==1,][2,]

# this needs to be reoslved earlier, see #remdupl
unique(ps[kaid=="2_050_046_08",]) # couldn't be simpler



class(n9sf[n9inbuf[[1]],1])


st_crs(cc2)

st_crs(cluster_centroids)


plot(cc2[cc2$clusterid=="42_48",])
plot(n9sf[n9sf$clusterid=="42_48",1], col="red")






n9sf[n9sf$clusterid=="42_48",1]

xy <-  st_cast(cluster_centroids, "MULTIPOLYGON")
cluster_centroids
#cluster_centroids$clusterid <- 1:3
class(cluster_centroids)
plot(cluster_centroids)





nrow(cluster_centroids)

centrX
class(centrX)

nrow(cluster_centroids)
cluster_centroids
cluster_centroids$clusterid <- n9_clusterids

cluster_centroids2<- st_as_sf(cluster_centroids)

plot(cluster_centroids2)




data.frame(centrX)

c2 <- data.table(clusterid=cluster_centroids[,2], geom=cluster_centroids[,1])
c2
c3<- st_as_sf(c2)


rbind(st_as_sf(centrX), st_as_sf(centrX))

plot(c3)

cluster_centroids
data.frame(cluster_centroids)
class(cluster_centroids)
cluster_centroids <- st_as_sf(cluster_centroids)


nrow(cluster_centroids)
length(n9_clusterids)
class(cluster_centroids)
class(centrX)
plot(cluster_centroids)



centrX <- st_centroid(n9sf[n9sf$clusterid==clidX, "clusterid"])
# distance to diagonally adjacebnt clusters sqrt(12^2+12^2) --> 18km buffer















#### digression: checking & visualising disturbance intensity ####

ps[layer==1, table(Storm_inv_severity)]

ps[layer==1, hist(V_killedstorm, breaks=30, )]
ps[layer==1 & V_killedstorm>0, hist(V_killedstorm, breaks=30, )]
ps[layer==1 & V_killedstorm>0 & V_killedstorm<50 , hist(V_killedstorm, breaks=30, )]


vkilled_hist_all<- ggplot(ps[layer==1 & V_killedstorm>0], aes(x=V_killedstorm))+
  geom_histogram(binwidth=5, fill="lightgrey", col="darkgrey")+
  xlab("Volume of killed trees, m3/ha")+
  ylab("N inventoried plots")+
  ggtitle("V of killed trees (>=1m3/ha)")
vkilled_hist_all


vkilled_hist_max50 <- ggplot(ps[layer==1 & V_killedstorm>0 & V_killedstorm<=50], aes(x=V_killedstorm))+
  geom_histogram(binwidth=1, fill="lightgrey", col="darkgrey")+
  xlab("Volume of killed trees, m3/ha")+
  ylab("N inventoried plots")+
  ggtitle("V of killed trees (1 - 50m3/ha)")
vkilled_hist_max50

vkilled_hists <- ggarrange(vkilled_hist_all, vkilled_hist_max50, ncol=1)
ggsave(vkilled_hists, file="plots/vkilled_hists.pdf", width=5, height=8)

nrow(ps[layer==1 & V_killedstorm==0])

1048/1717

plot(ps$Storm_inv_severity~ps$V_killedstorm)
plot(ps$DevClass~ps$V_killedstorm)


ps[, mean(V_killedstorm), by=Storm_inv_severity]
ps[, median(V_killedstorm), by=Storm_inv_severity]

# ok, so severity class 2 should provoke mgmt (spruce 10, pine 20m3 legal limit)
# class 1 might at least for spruce be (partialy) considered for mgmt
ps[Storm_inv_severity==1 & layer==1, hist(V_killedstorm)]

ps[Storm_inv_severity==1 & layer==1, hist(V_killedstorm)]
ps[Storm_inv_severity==1 & layer==1 & spec==1, hist(V_killedstorm)]
ps[Storm_inv_severity==1 & layer==1 & spec==2, hist(V_killedstorm)] # spruce: <half over legal limit
# note: simplification, just looking at layer 1 species here...

st_area(aoi_concave_bfd2)/1000000



thresh <- 0
map_intensity <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2, ) +
  geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
  geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
  
  
  xlim(185000, 500000) +
  ylim(6600000, 7050000)+
  scale_colour_manual(values=c(nodist="green", dist="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance"))+
  scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
  ylab("")+
  xlab("")+
  ggtitle("Post-storm inventory: disturbance intensity")+
  theme(legend.position="bottom", legend.direction="vertical")

map_intensity

ggsave(map_intensity, file="plots/map_distintens_noaddplot_v0.1.pdf", height=7, width=4.2)




map_overview <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2 ) +
  geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="steelblue", alpha=0.6) +
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  
  # xlim(185000, 500000) +
  # ylim(6600000, 7050000)+
  # scale_colour_manual(values=c(nodist="green", dist="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance"))+
  # scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
  ylab("")+
  xlab("")

map_overview
ggsave(map_overview, file="plots/map_overview.pdf", height=5, width=3)



# adding gapfilling plots (not in us)
thresh <- 0
map_intensity_add <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2, ) +
  geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_sf(data=n9ss_sf[n9ss_sf$maaluo==1,], aes(colour = "nodinv", show.legend = 3), , shape=3, size=1.2, alpha=0.3) + # only productive forest land...
  
  # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
  geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
  xlim(185000, 500000) +
  ylim(6600000, 7050000)+
  scale_colour_manual(values=c(nodist="green", dist="magenta", nodmeas="grey"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodmeas="not inventoried \n in post-dist inventory"))+
  scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
  ylab("lattitude")+
  xlab("longitude")+
  ggtitle("Post-storm inventory: disturbance intensity")

map_intensity_add


#### CHECKING SELECTION OF CLUSTERS THAT SHOULD BE INCLUDED IN THE POST-STORM INVENTORY ####
# based on conditions
# min 3 plots with devclass 5-6
# if only 2 plots with devclass 5-6, there need to be 'several' (interpreted as >=2)

# devclasses
# focus cohort
table(n9ss$kehluo, useNA = "ifany")
table(is.na(n9ss$kehluo)) #more than 50% NAs
# cohort 2
table(is.na(n9ss$j2kehluo)) # just 4% non-NA
table(n9ss$j2kehluo) 

table(ps[layer==1, DevClass], useNA = "ifany") # none in PS

n9ss[, clusterid:=paste(lohx, lohy, sep="_")]
n9ss[, n_devclass56:=sum(kehluo%in%c(5,6)), by=clusterid] 
n9ss[, n_devclass48:=sum(kehluo%in%c(4:8)), by=clusterid]

n9ss[clusterid=="26_40"]


#n9ss[, .(mean(n_devclass56), in_ps), by=clusterid][, 2:3]
hist(n9ss[, mean(n_devclass56), by=clusterid]$V1)
table(n9ss[, mean(n_devclass56), by=clusterid]$V1)

# ok, so most clusters in the non-inventoried plots have less than 3 devclasses 5-6 in subplots
# 17 clusters >= 3 
# note: this is only considering the 'main' cohort's dev class, i.e. seed trees might be excluded
# but these are few (see above, ~20 plots)

# exclude those clusters with 3 devclass 5-6 plots? these should have been inventoried, and probably weren't due to accessibility


# check condition "2 plots with devclass 5-6, several 4-8"
# i.e. there should be at least 4 devclass 4-8 plots (2 of devclass 5/6 + at least 2 devclass 4-8)
hist(n9ss[n_devclass56==2, mean(n_devclass48), by=clusterid]$V1)
table(n9ss[n_devclass56==2, mean(n_devclass48), by=clusterid]$V1)
# just 13 clusters that should have been included due to this condition

hist(n9ss[n_devclass56==2, mean(n_devclass48), by=clusterid]$V1)

# now check non-focus cohort

n9ss[, n_devclass56_allcohorts:=sum(kehluo%in%c(5,6), j2kehluo%in%c(5,6)), by=clusterid]
n9ss[, n_devclass48_allcohorts:=sum(kehluo%in%c(4:8), j2kehluo%in%c(4:8,6)), by=clusterid]

table(n9ss[, mean(n_devclass56_allcohorts), by=clusterid]$V1)

n9ss[, plot(n_devclass56, n_devclass56_allcohorts)]

table(n9ss[n_devclass56_allcohorts==2, mean(n_devclass48_allcohorts), by=clusterid]$V1)

n9ss[,length(unique(clusterid))]

ps[, clusterid:=paste(kuv_lohx, kuv_lohy, sep="_")]
ps[, length(unique(clusterid))]


# not that many clusters in the first place!!
# ps: 237, potential ps

clusterids_in_ps <- ps[, unique(clusterid)]

n9ss[, cluster_in_ps:=ifelse(clusterid%in%clusterids_in_ps, T, F)]

table(n9ss[cluster_in_ps==T, mean(n_devclass56_allcohorts), by=clusterid]$V1)
# 10 clusters that should have been included based on non-ps plots only (cluster's plot n of devclasses 5,6 >2)
# i.e. the cluster was ps-inventoried, and the remaining non-inventoried ones would still justify getting there
# i.e. they were probably dropped due to accessibility [or: CC in between? // CHECK IF AVAILABLE]
temp<- n9ss[cluster_in_ps==T, mean(n_devclass56_allcohorts)>2, by=clusterid]
temp2<- temp[V1==T, clusterid]
n9ss[clusterid%in%temp2, check_clselec:="cl.in.ps_min3.dclass56"]


table(n9ss[cluster_in_ps==F, mean(n_devclass56_allcohorts), by=clusterid]$V1)
# 7 clusters that were not checked at all even though the conditions would have been fulfilled
# i.e. probably outside of the inventoried area
# check visually? -- No, not at the borders
temp<- n9ss[cluster_in_ps==F, mean(n_devclass56_allcohorts)>2, by=clusterid]
temp2<- temp[V1==T, clusterid]
n9ss[clusterid%in%temp2, check_clselec:="cl.notin.ps_min3.dclass56"]



table(n9ss[n_devclass56_allcohorts==2 & cluster_in_ps==T, mean(n_devclass48_allcohorts), by=clusterid]$V1)
# 4 clusters that should have been included based on non-ps plots only
temp<- n9ss[n_devclass56_allcohorts==2 & cluster_in_ps==T, mean(n_devclass48_allcohorts)>3, by=clusterid]
temp2<- temp[V1==T, clusterid]
n9ss[clusterid%in%temp2, check_clselec:="cl.in.ps_2dclass56.min4dclass48"]




table(n9ss[n_devclass56_allcohorts==2 & cluster_in_ps==F, mean(n_devclass48_allcohorts), by=clusterid]$V1)
# 9 clusters that were not checked at all even though the conditions would have been fulfilled
# i.e. probably outside of the inventoried area
# check visually?
temp<- n9ss[n_devclass56_allcohorts==2 & cluster_in_ps==F, mean(n_devclass48_allcohorts)>3, by=clusterid]
temp2<- temp[V1==T, clusterid]
n9ss[clusterid%in%temp2, check_clselec:="cl.notin.ps_2dclass56.min4dclass48"]

table(n9ss[, check_clselec], useNA="ifany")

# UPDATE: this includes non-productive forest plots in the lsuters in question (see)


table(n9ss[maaluo==1, check_clselec], useNA="ifany")







#### DEVELOPMENT CLASS NAs ####
# 54% of plots have NAs for development class
# note: even temporarily unstocked stands should have a value (1)
table(n9ss[, is.na(kehluo)])

table(n9ss[cluster_in_ps==T, kehluo], useNA = "ifany")
table(n9ss[cluster_in_ps==F, kehluo], useNA = "ifany")

# no dbh, some have BA and species indicated
table(n9ss[is.na(kehluo), keskilpm])
table(n9ss[is.na(kehluo), kuvppa], useNA = "ifany")
table(n9ss[is.na(kehluo), paaplaji], useNA = "ifany")

table(n9ss[is.na(kehluo), is.na(kuvppa)], useNA = "ifany")
table(n9ss[is.na(kehluo), is.na(paaplaji)], useNA = "ifany")

# unproductive forests or other non-forest land types?
# Susanne: check maaluo
table(n9ss[is.na(kehluo), maaluo], useNA = "ifany")
n9ss$maaluo
maaluo_devclassNA<- data.table(table(n9ss[is.na(kehluo), maaluo], useNA = "ifany"))
maaluo_devclassNA[, landclass:=c("poorly productive forest", "unproductive forest", "other forest land", "agriculture", "built-up land", "infrastructure", "power lines", "inland water", "sea")]
names(maaluo_devclassNA) <- c("maaluo_code", "N_plots", "maaluo_desc")
setcolorder(maaluo_devclassNA, c(1,3,2))

maaluo_devclassNA
# ok, that's it, NA in devclass == not a productive forest (1)


#### 

n9ss[, table(check_clselec, useNA = "ifany"), ]

n9ss_sf2 <- st_as_sf(n9ss)
st_write(n9ss_sf2, dsn="data/nfi9_preselect_checkselection.gpkg", driver="GPKG", delete_dsn=T)

n9ss_sf3 <- st_as_sf(n9ss[maaluo==1,])
st_write(n9ss_sf3, dsn="data/nfi9_preselect_checkselection_prodfor.gpkg", driver="GPKG", delete_dsn=T)


#### PREPARE/CHECK PREBAS INPUT

# subset for productive forests
n9ss2 <- n9ss[maaluo==1, ] 
nrow(n9ss2)

#devclasses

# 1 Temporarily unstocked areas 
# 2 Young seedling stands
# 3 Advanced seedling stands 
# 4 Young thinning stands 
# 5 Advanced thinning stands 
# 6 Mature stands
# 7 Shelter tree stands
# 8 Seed tree stands


n9ss2[, hist(kehluo)]
n9ss2[, hist(j2kehluo)]

ps[, hist(DevClass)]


### DBH ### 

n9ss2[, hist(keskilpm)]
n9ss2[, sum(is.na(keskilpm))]/nrow(n9ss2)
# still 54% without DBH

# check with devclass
n9ss2[,table(kehluo)] # 50% seedling stands
n9ss2[, mean(keskilpm), by=kehluo]
n9ss2[, sum(is.na(keskilpm)), by=kehluo]
n9ss2[, sum(!is.na(keskilpm)), by=kehluo]
# all but seedling stands do have DBH.

### BA ### 
n9ss2[, hist(kuvppa)]
n9ss2[, sum(is.na(kuvppa))]/nrow(n9ss2)
# all with BA

n9ss2[, hist(j2ppa)] #secondary cohort BA
# substract from total kuvppa to arrive at focus cohort BA



### H ###
n9ss2[, hist(keskipit/10)]
n9ss2[, sum(is.na(keskipit))]/nrow(n9ss2)
n9ss2[, mean(keskipit), by=kehluo]
n9ss2[, sum(is.na(keskipit)), by=kehluo]
n9ss2[, sum(!is.na(keskipit)), by=kehluo]

# H only available for seedling stands




### SPECIES ###

# species proportions
n9ss2[, hist(paaplajios/10)]
n9ss2[, hist(sivplaji1os/10)]
n9ss2[, hist(1-sivplaji1os/10-paaplajios/10)]

n9ss2[, range(1-sivplaji1os/10-paaplajios/10, na.rm=T)]


n9ss2[kehluo%in%c(2,3), hist(paaplajios/10)]

n9ss2[, sum(is.na(paaplajios))] # unstocked?
n9ss2[kehluo==1, sum(is.na(paaplajios))] #yes.


# species coding

n9ss2[, table(paaplaji, useNA = "ifany")]
n9ss2[, table(sivplaji1, useNA = "ifany")]
n9ss2[, table(sivplaji2, useNA = "ifany")]


n9ss2[, spec1:=paaplaji]
n9ss2[, spec2:=sivplaji1]
n9ss2[, spec3:=sivplaji2]


## Simplify species (adapted from Mikko's pre-processing)
n9ss2[spec1 %in% c(3:10, paste("B", 0:9, sep="")), spec1:=3]
n9ss2[spec1 %in% c("A1", "A2", "A3", "A8"), spec1:=1]
n9ss2[spec1 %in% c("A4", "A5", "A6", "A7", "A9", "A0"), spec1:=2]

n9ss2[spec2 %in% c(3:10, paste("B", 0:9, sep="")), spec2:=3]
n9ss2[spec2 %in% c("A1", "A2", "A3", "A8"), spec2:=1]
n9ss2[spec2 %in% c("A4", "A5", "A6", "A7", "A9", "A0"), spec2:=2]

n9ss2[spec3 %in% c(3:10, paste("B", 0:9, sep="")), spec3:=3]
n9ss2[spec3 %in% c("A1", "A2", "A3", "A8"), spec3:=1]
n9ss2[spec3 %in% c("A4", "A5", "A6", "A7", "A9", "A0"), spec3:=2]


n9ss2[, table(spec1)]
n9ss2[, table(spec2)]
n9ss2[, table(spec3)]

## secondary cohort species: 
# kuv_j2paaplaji, kuv_j2sivplaji1, kuv_j2sivplaji2),

