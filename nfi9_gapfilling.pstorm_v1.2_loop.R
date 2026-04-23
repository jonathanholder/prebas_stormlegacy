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


#### GAPFILLING LOOP ####
for(clusterx in 1:nrow(cluster_bfd)){
  #for(clusterx in 1:3){
  #clusterx <- 255 # checking devclass3 dist #ghostdist 
  #clusterx <- 213 # checking devclass3 dist #ghostdist 
  setkey(n9, originalorder)
  
  clusteridx<- cluster_bfd[clusterx, ]$clusterid
  #print(paste("starting cluster", clusteridx))
  s <- Sys.time()
  ## post-storm subset of plots within focus cluster's buffer
  psx1<- ps[psinbuf[[clusterx]], ]
  # psx1[kaid=="1_034_050_18", ]
  # ps[kaid=="1_034_050_18", ]
  # ---> troubleshoot: psx1 doesn't include all layers
  #psx1$DevClass
  psx1[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
  #psx1[, kaid]
  
  #ps[kaid=="1_042_048_15",]
  
  #psx1[, .(maxdevclass, kaid)]
  
  
  
  
  psx1[layerstat=="focus", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
  psx1[layerstat=="secondary", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
  
  
  # share of disturbed plots per spec/devclass
  psx2<- psx1[cohort_damaffected==T, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=maxdevclass]# a bit awkward, >=0 is total number, difficult to get otherwise; note: this considers stand-level V_killedstorm in all three layers of the larger devclass cohort, but as it's a ratio, that's fine.
  setnames(psx2, "V1", "gapf_distprob", skip_absent=TRUE)
  
  
  psxx <- psx1[cohort_damaffected==T & V_killedstorm>0, mean(V_killedstorm/BA_layer_tot), by=maxdevclass]
  setkey(psxx, maxdevclass)
  setkey(psx2, maxdevclass)
  
  psx3 <- psxx[psx2]
  setnames(psx3, "V1", "gapf_v_per_ba_dam")
  psx3[is.na(gapf_v_per_ba_dam), gapf_v_per_ba_dam:=0]
  
  
  # note: this now uses the larger cohort (cohort_damaffected==T); all three layers in that, but as it's the same for all layers, that doesn't matter
  
  #UPDATE: switching to total 'layer' ba (layer here indicating cohort/ prebas layers 1:3, i.e. the total ba of the focus cohort the development class refers to)
  
  
  n9_clustx3<- n9[clusterid==clusteridx, ]
  n9_clustx3[, withinclusterorder:=1:nrow(n9_clustx3)]
  
  ####
  ####
  #setnames(psx3, "DevClass", "maxdevclass")
  setkey(n9_clustx3, maxdevclass)
  setkey(psx2, maxdevclass)
  n9_clustx4 <- psx3[n9_clustx3,]
  
  n9_clustx4[, gapf_distsampled:=ifelse(is.na(gapf_distprob), 0, sample(c(0:1), size=1, replace=T, prob=c(1-gapf_distprob, gapf_distprob))), by=kaid] # sample 0/1 (dist/nodist) based on distprob
  
  n9_clustx4[, gapf_vkilled:=gapf_distsampled*maxdevclass.cohort_ba*gapf_v_per_ba_dam] # replacement to use the 'damage-inducing' cohort's ba
  # single variable transfer, didn't find a proper way to merge (and not crash R)
  
  # 
  # nrow(n9[clusterid==clusteridx,])
  # n9[clusterid==clusteridx,]
  # 
  setkey(n9_clustx4, withinclusterorder)
  
  n9[clusterid==clusteridx, gapf_distprob:=n9_clustx4[, gapf_distprob]]
  n9[clusterid==clusteridx, gapf_v_per_ba_dam:=n9_clustx4[, gapf_v_per_ba_dam]]
  n9[clusterid==clusteridx, gapf_distsampled:=n9_clustx4[, gapf_distsampled]]
  n9[clusterid==clusteridx, gapf_vkilled:=n9_clustx4[, gapf_vkilled]]
  
  n9[clusterid==clusteridx, ]
  #print(paste0("cluster ", clusteridx, " done, time elapsed: ",  round(Sys.time()-s,2)))
  
  # n9_clustx4[, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled, ba_tot, paaplaji)]
  # n9[clusterid==clusteridx, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled, ba_tot, paaplaji)]
  
}

#### CHECKING GAPFILLING RESULTS ####


n9[, hist(gapf_vkilled)]
n9[, sum(is.na(gapf_vkilled))]
n9[, gapf_vkilled]


n9[is.na(gapf_vkilled), gapf_vkilled:=0]
n9[is.na(gapf_distprob), gapf_distprob:=0]

tot_vkilled <- n9[, sum(gapf_vkilled)]



# GAPFILLINGF NFI9 SUMMARY

setkey(n9, maxdevclass)
gapf_by_dclass <- n9[maxdevclass>3, mean(gapf_distprob, na.rm=T), by=maxdevclass]
setnames(gapf_by_dclass, "V1", "gapf_mean_distprob")
setkey(gapf_by_dclass, maxdevclass)

#gapf_by_dclass <- gapf_by_dclass[maxdevclass>3,]

gapf_by_dclass$gapf_n_tot <- n9[maxdevclass>3, sum(gapf_vkilled>=0), by=maxdevclass]$V1
gapf_by_dclass$gapf_n_dist <- n9[maxdevclass>3, sum(gapf_vkilled>0), by=maxdevclass]$V1
gapf_by_dclass[,gapf_sharedistsampled:=gapf_n_dist/gapf_n_tot]

#gapf_by_dclass$gapf_vkilled_mean <- n9[gapf_vkilled>0, mean(gapf_vkilled), by=maxdevclass]$V1

n9temp <- n9[gapf_vkilled>0, .(gapf_vkilled_mean=mean(gapf_vkilled)), by=maxdevclass]
gapf_by_dclass <- n9temp[gapf_by_dclass]
n9temp <- n9[gapf_vkilled>0, .(gapf_vkilled_median=median(gapf_vkilled)), by=maxdevclass]
gapf_by_dclass <- n9temp[gapf_by_dclass]


round(gapf_by_dclass,2)



# PS SUMMARY FOR COMPARISON

ps[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
setkey(ps, maxdevclass)

ps_by_dclass<- ps[, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=maxdevclass]




ps[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
n9[, gapf_vkilled]
n9[is.na(gapf_vkilled), gapf_vkilled:=0]


ps_by_dclass<- ps[, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=maxdevclass]
setnames(ps_by_dclass, "V1", "psi_sharedist")
#setkey(ps_by_dclass, maxdevclass)

ps_by_dclass$psi_n_tot<- ps[, sum(V_killedstorm>=0)/6, by=maxdevclass][,2]
ps_by_dclass$psi_n_dist<- ps[, sum(V_killedstorm>0)/6, by=maxdevclass][,2]


#ps_by_dclass[, sum(n_tot)] #checking reference/total number of stands, ok


ps_by_dclass$psi_vkilled_mean<- ps[V_killedstorm>0, mean(V_killedstorm), by=maxdevclass][,2]
ps_by_dclass$psi_vkilled_median<- ps[V_killedstorm>0, median(V_killedstorm), by=maxdevclass][,2]

setkey(ps_by_dclass, maxdevclass)
ps_by_dclass



gapfilling_resoverview_out<- round(ps_by_dclass[gapf_by_dclass],2)
gapfilling_resoverview_out
fwrite(gapfilling_resoverview_out, paste0("data/gapfillingloop/summaries/gapfilling_resoverview_out", runX, ".csv"))
# 
# mapview(nfi9aoi_12kmgrid)
# 
# mapview(pstorm_sf2)
# mapview(nfi9aoi_12kmgrid)
# 
# all(av_ps[, kaid]%in%nfi9aoi_12kmgrid$kaid)
# all(av_ps[, kaid]%in%nfi9aoi_12kmgrid$kaid)
# all(av_gf[, kaid]%in%nfi9aoi_12kmgrid$kaid)
# 
# save(nfi9aoi_12kmgrid, file="data/nfi9_sf_allwithinAOI_preservationareaflagging.Rdata")


