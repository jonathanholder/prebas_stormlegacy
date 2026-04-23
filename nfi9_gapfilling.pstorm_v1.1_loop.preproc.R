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






#### DATA PREPARATION ####

#### -- POST-STORM INVENTORY ####
# read storm inventory data (Mikko's pre-processing)
ps <- fread("data/resonate-case-inputs-and-storm.txt")

# create plot ID
ps[, dummyid:=paste(x, y)]
nrow(ps)/ps[, length(unique(dummyid))]
# 1717 plots with 6 layers each
ps[, id:=rep(1:1717, each=6)]


# easy-to-use var names (additional)

ps[, spec:=Species]
ps[, h:=Hpredicted_rf]
ps[, d:=D]
ps[, ba:=BA]
ps[, layer:=Layer]
ps[, age:=Age]
ps[, layerstat:=ifelse(Layer<4, "focus", "secondary")]
ps[, year:=as.numeric(str_sub(pvm,-2,-1))+1900]

setnames(ps, c("D", "BA", "Layer", "Age"), c("D_orig", "BA_orig", "Layer_orig", "Age_orig"), skip_absent=TRUE)
# note: sf needs unique (case-insensitive) col names to write a gpkg...
# keeping these for later checks

# remove NAs
ps[is.na(Species), Species:=0]
ps[is.na(h), h:=0]
ps[is.na(d), d:=0]
ps[is.na(ba), ba:=0]
ps[is.na(spec), spec:=0]
#ps[spec==0, age:=0]

# ADDING NFI9 IDS
# NFI9 kaid: can actually be concatenated from first four cols of pstorm inventory

# kuv_lohmuo kuv_lohy kuv_lohx kuv_koeala
# region _ lat _ lon _ plot
# slots: X_XXX_XXX_XX
#install.packages("numform")

# create kaid elements with correct padding with zeroes
ps[, id1:=kuv_lohmuo]
ps[, id2:=f_pad_zero(kuv_lohy, width = 3, pad.char = "0")]
ps[, id3:=f_pad_zero(kuv_lohx, width = 3, pad.char = "0")]
ps[, id4:=f_pad_zero(kuv_koeala, width = 2, pad.char = "0")]

# aand combine
ps[, kaid:=paste(id1, id2, id3, id4, sep="_")]
ps[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]

#### ---- EXCLUDE PLOTS IN S-W ARCHIPELAGO ####

# convert ps to sf for use in qgis to identify peripheral plots
pstorm_sf<- st_as_sf(ps[layer==1,], coords=c("x", "y"), crs=3067)

# directly using this confuses concaveman for some reason, so just use it to get the ids to exclude in qgis
plotexclude <- data.table(st_read("data/pstormnfi_plotstoexclude_marked.gpkg"))
ids.to.exclude <- plotexclude[exclude_archipelago==1, id]
ps <- ps[!id%in%ids.to.exclude, ]
pstorm_sf <- pstorm_sf[!pstorm_sf$id%in%ids.to.exclude,]


#### -- NFI9 ####

nfi9<- data.table(read.delim2("/projappl/project_2000994/snow-wind-reanalysis/data/vmi9_kuv.dat", sep=" "))
nfi9_sf <- st_as_sf(nfi9, coords=c("ikoonim", "pkoonim"))
st_crs(nfi9_sf) <- 2393#4326

#### HARMONISE COORDINATES ####


# coordinates/CRS fo pstorm inventory unclear, offset of ~3km
# --> use nfi9 coords, those seem accurate (land/water/infrastructure plots checked)
nfi9coords<- nfi9[, .(kaid, ikoonim, pkoonim)]
names(nfi9coords) <- c("kaid", "x_nfi9", "y_nfi9")
nfi9coords2 <- unique(nfi9coords)

ps<- merge(x=ps, y=nfi9coords2, by="kaid", all.x=T, all.y=F)
#nrow(dat)/6
pstorm_sf2<- st_as_sf(ps[layer==1,], coords=c("x_nfi9", "y_nfi9"), crs=2393)




#### CREATING AOI #### 
# legacy: convex hull
aoi_ch<- st_convex_hull(st_union(pstorm_sf)) #too big

# concave hull
#install.packages("concaveman")
aoi_concave2<- concaveman(pstorm_sf, concavity=2) ## USING THIS FOR NOW
aoi_concave1.5<- concaveman(pstorm_sf, concavity=1.5)
aoi_concave1.2<- concaveman(pstorm_sf, concavity=1.2)

# buffer with 50% of permanent NFI9 grid resolution (to get representative total area)
aoi_concave_bfd2 <- st_buffer(aoi_concave2, dist=6000)
aoi_concave_bfd1.5<- st_buffer(aoi_concave1.5, dist=6000)
aoi_concave_bfd1.2<- st_buffer(aoi_concave1.2, dist=6000)

# plotting to check: 
# p <- ggplot()+ 
#   geom_sf(data=fi2) +
#   geom_sf(data=aoi_ch, col="darkblue", fill=NA) +
#   # geom_sf(data=aoi_concave, col="darkred", fill=NA) +
#   #geom_sf(data=aoi_concave_bfd, col="pink", fill=NA) +
#   geom_sf(data=aoi_concave_bfd2, col="purple", fill=NA) +
#   geom_sf(data=aoi_concave_bfd1.5, col="green", fill=NA) +
#   geom_sf(data=aoi_concave_bfd1.2, col="red", fill=NA) +
#   
#   geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#   coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
#   annotation_scale(location = "bl", width_hint = 0.5)+
#   geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, col="darkred")
# 
# p

# concavity=2 seems most reasonable, tight, but not following all 'cavities'
#st_write(aoi_concave_bfd2, dsn="data/aoi_concave_bfd2.gpkg", driver="GPKG")


#### GAPFILLING ####
# concept:
# buffer of ~8 clusters around each NFI plot to be added
# from pstorm data: 
### calculate fraction of disturbed stands for development class
### calculate mean disturbed V / total BA (scaling) for each devclass
# for each NFI9 plot to be added: 
### use fraction (devclass) as probability that a stand is disturbed
### apply mean disturbed V / total BA


#### NOTE: originally planned to do this by development AND species; as the post-storm inventory doesn't specify what cohort and species has been affected by the indicated damaged vol/N, this might not be very informative (all damage might have affected only spruces even though they only make up 20% of the stand); dominant species difficult to establish, as all heights in higher development classes are modelled based on identical cohort-wide mean diameters (species-specific)


#### FURTHER FILTERING OF NFI9: PERMANENT PLOTS, CENTRE STANDS, KAID... ####

# clip NFI9 to AOI
# ATTENTION: TRANSFORMATION MIGHT BE AN ISSUE!!
# 2923 --> 3067
nfi9_sf2 <- st_transform(nfi9_sf, st_crs(aoi_concave_bfd2))
nfi9aoi <- st_filter(nfi9_sf2, aoi_concave_bfd2)

# the pstorm nfi samples only at a 12*12km grid (instead of the 6*6 grid of the regular nfi) / Update: these are the permanent plots
# this should be apparent in the kaid structure; basically filter out every second id in n/s and e/w directions.
# check this externally in qgis

# --> systematic naming of ids, just use only even kuv_lohy and kuv_lohx values

nfi9aoi_12kmgrid <- subset(nfi9aoi, lohx%%2==0 & lohy%%2==0)
# nrow(nfi9aoi)
# nrow(nfi9aoi_12kmgrid)

# Re-establish n9 here
n9 <- data.table(nfi9aoi_12kmgrid)
n9[, year:=as.numeric(str_sub(pvm,-2,-1))+1900]

# subset n9: r the plots already in the pstorm inventory
# and only use stand (kuvio) = 1; stand within which the plot centre lies
kaids_in_ps<- ps[, kaid]
n9ss<- n9[kuvio==1 & !kaid%in%kaids_in_ps]

# exclude non-productive forest NFI plots
n9 <- n9ss[maaluo==1,]


# add easy-to-read key variables
n9[, domspec:=paaplaji]
n9[, devclass:=kehluo]
n9[, ba_tot:=kuvppa]

## Simplify species (adapted from Mikko's pre-processing)
## move to a better place, now here just to get dist gapfilling going
n9[domspec %in% c(3:10, paste("B", 0:9, sep="")), domspec:=3]
n9[domspec %in% c("A1", "A2", "A3", "A8"), domspec:=1]
n9[domspec %in% c("A4", "A5", "A6", "A7", "A9", "A0"), domspec:=2]

n9[, domspec:=as.numeric(domspec)]

# now using only dominant species ba for disturbed vol scaling
# so add that to n9
# from mikko's pre-processing:
# get focus cohort 
#PPA = c(rep(kuvppa-ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3), 
#rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory

# legacy: [replaced by maxdevclass_ba below]
#n9[, focuscohort_ba:= kuvppa-ifelse(is.na(j2ppa), 0, j2ppa)] # ba of focus cohort (if there is an additional cohort, subtract that)
# attention: this means that if the secondary cohort is 'responsible' for the damage, the damaged volume is still scaled to the focus cohort ba!!

#### MAXDEVCLASS BA ####
n9[, maxdevclass:=max(kehluo, j2kehluo, na.rm=T), by=kaid]
table(n9[, maxdevclass])
n9[, maxdevclass.cohort_ba:= 999]# to overwrite for development
n9[, maxdevclass.cohort_ba:= ifelse(kehluo>=j2kehluo | is.na(j2kehluo), kuvppa-ifelse(is.na(j2ppa), 0, j2ppa), maxdevclass.cohort_ba)]# if fiocus cohort is of higher devclass, subtract secondary ba from total ba, otherwise leave as is
#n9[, sum(is.na(maxdevclass.cohort_ba))]
n9[, maxdevclass.cohort_ba:= ifelse(kehluo<j2kehluo & !is.na(j2kehluo), j2ppa, maxdevclass.cohort_ba)]# if fiocus cohort is of lower devclass, directly take secondary ba, otherwise leave as is
n9[, sum(is.na(maxdevclass.cohort_ba))]

n9[, focuscohort_domspecshare:=paaplajios/10] # share of main spec (paaplaji) within focus cohort
n9[, focuscohort_domspecba:=focuscohort_domspecshare*ba_tot] # ba of dominant spec in focus cohort

n9[, seedshelter:=ifelse(j2kehluo>kehluo, T, F)]

n9[, clusterid:=paste(lohmuo, lohx, lohy, sep="_")] # !!! includes lohmuo 1&2 (sampling regions), i.e. two sets of grids!!
n9sf <- st_as_sf(n9)



ps[, clusterid:=paste(kuv_lohmuo,kuv_lohx, kuv_lohy, sep="_")]
pssf <-  transform(st_as_sf(ps, coords=c("x_nfi9", "y_nfi9"), crs=2393), st_crs(n9sf))


# first: check in qgis that the clusters are now really matching
# st_write(n9sf, dsn="data/nfi9_subset_gapfilldist_pre.gpkg", driver="GPKG", delete_dsn=T)
# st_write(pssf, dsn="data/pstorm_nfi9coords_gapfilldist_pre.gpkg", driver="GPKG", delete_dsn=T)
# 

#### NFI CLUSTERS ####
# to save computing time: calculate centroids of clusters, always use complete cluster variables to get pstorm variables for gappfilling

n9_clusterids <- n9[, unique(clusterid)]
#clidX <- n9_clusterids[99]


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
#plot(cc2)

# st_write(cc2, dsn="data/nfi9_clustercentroids_v0.1.gpkg", driver="GPKG", delete_dsn=T)

##### double-checked in qgis, all centroids are reasonable, and the pstorm plots are now alligned with the nfi plots in the cluster pattern.

cluster_bfd<- st_buffer(cc2, 20000) # aim: select closest 8 clusters; theoretical distance between diagonal plots ~17km, to the second closest in ordinal directions 24, so 20 should be fine
#plot(cluster_bfd)


#ps<- merge(x=ps, y=nfi9coords2, by="kaid", all.x=T, all.y=F)
#nrow(dat)/6
#pstorm_sf2<- st_as_sf(ps[layer==1,], coords=c("x_nfi9", "y_nfi9"), crs=2393)


pssf<- st_transform(pssf, st_crs(n9sf)) #ps still in 2393
psinbuf<- st_intersects(cluster_bfd, pssf)

n9[, originalorder:=1:nrow(n9)]# pre-loop order (changed after loop to maxdevclass for summaries; return to original order t start of loop)


nrow(nfi9aoi)
library(mapview)
mapview(nfi9aoi)
