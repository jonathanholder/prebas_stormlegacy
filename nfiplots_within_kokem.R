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


# read storm inventory data (Mikko's pre-processing)
dat <- fread("data/resonate-case-inputs-and-storm.txt")

names(dat)
plot(dat$kuv_lohy~dat$y)
plot(dat$kuv_lohx~dat$x)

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

dat[, layerstat:=ifelse(Layer<4, "dominant", "understorey")]

dat[is.na(Species), Species:=0]
dat[is.na(h), h:=0]
dat[is.na(d), d:=0]
dat[is.na(ba), ba:=0]
dat[is.na(spec), spec:=0]
dat[spec==0, age:=0]


p <- ggplot()+ 
  geom_sf(data=fi2) +
  geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, col="darkred")

p
#





# convert dat to sf for use in qgis
# to delineate preliminary AOI
setnames(dat, c("D", "BA", "Layer", "Age"), c("D_orig", "BA_orig", "Layer_orig", "Age_orig"))# note: sf needs unique (case-insensitive) col names to write a gpkg...

# length(names(dat))
# length(unique(toupper(names(dat))))

pstorm_sf<- st_as_sf(dat[layer==1,], coords=c("x", "y"), crs=3067)
# 
# # just checking....
# p2 <- ggplot()+ 
#   geom_sf(data=fi2) +
#   geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#   coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
#   annotation_scale(location = "bl", width_hint = 0.5)+
#   geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, col="darkred", alpha=0.5)+
#   geom_sf(data=pstorm_sf, col = "orange", shape=5, alpha = 0.5)
#   
# 
# p2

#st_write(pstorm_sf, dsn="data/pstormnfi.gpkg")


pstorm_sf
#### EXCLUDE PLOTS IN S-W ARCHIPELAGO ####
# directly using this confuses concaveman for some reason, so just use it to get the ids to exclude in qgis

plotexclude <- data.table(st_read("data/pstormnfi_plotstoexclude_marked.gpkg"))
ids.to.exclude <- plotexclude[exclude_archipelago==1, id]

dat <- dat[!id%in%ids.to.exclude, ]
pstorm_sf <- pstorm_sf[!pstorm_sf$id%in%ids.to.exclude,]
nrow(pstorm_sf)

st_crs(pstorm_sf)


#### READ NFI9 ####

nfi9<- read.delim2("/projappl/project_2000994/snow-wind-reanalysis/data/vmi9_kuv.dat", sep=" ")


nfi9_sf <- st_as_sf(nfi9, coords=c("ikoonim", "pkoonim"))
st_crs(nfi9_sf) <- 2393#4326

#st_write(nfi9_sf, dsn="data/nfi9.gpkg")


# within borders, so roughly ok:
p <- ggplot()+ 
  geom_sf(data=fi2) +
  geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_sf(data=nfi9_sf, col="lightblue", alpha=0.2, shape=3)+
  geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, col="darkred")

p

#### CREATE AOI #### 
# convex hull
aoi_ch<- st_convex_hull(st_union(pstorm_sf))

# concave hull
#install.packages("concaveman")
aoi_concave<- concaveman(pstorm_sf, concavity=2.5)
aoi_concave2<- concaveman(pstorm_sf, concavity=2)
aoi_concave1.5<- concaveman(pstorm_sf, concavity=1.5)
aoi_concave1.2<- concaveman(pstorm_sf, concavity=1.2)

aoi_concave_bfd <- st_buffer(aoi_concave, dist=6000)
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




# ATTENTION: TRANSFORMATION MIGHT BE AN ISSUE!!
# 2923 --> 3067
nfi9_sf2 <- st_transform(nfi9_sf, st_crs(aoi_concave))
nfi9aoi <- st_filter(nfi9_sf2, aoi_concave_bfd2)

# check ids in nfi9

names(nfi9aoi)
nfi9aoi$kid[1:10]
nfi9aoi$kaid[1:10]

length(unique(nfi9aoi$kid))
length(unique(nfi9aoi$kaid))
nrow(nfi9aoi)

# kaid: 'upper level' plots, not unique
# kid: unique, additional slot for some form of subplot?

# are these ids also available for the post-storm inventory?
# would be the easiest way without the need for spatial matching...


p <- ggplot()+ 
  
  geom_sf(data=fi2) +
  geom_sf(data=nfi9aoi, col="lightblue", shape=3)+
  geom_sf(data=pstorm_sf, col="darkred", shape=3)+
  geom_sf(data=aoi_concave_bfd, col="darkblue", fill=NA)+
  geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
  annotation_scale(location = "bl", width_hint = 0.5)
  
  

p


p <- ggplot()+ 
  geom_sf(data=fi2) +
  geom_sf(data=aoi_ch, col="darkblue", fill=NA) +
  geom_sf(data=aoi_concave, col="darkred", fill=NA) +
  geom_sf(data=aoi_concave_bfd, col="pink", fill=NA) +
  
  geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, col="darkred")

p


p <- ggplot()+ 
  geom_sf(data=fi2) +

  geom_sf(data=aoi_concave_bfd, col="darkblue", fill=NA) +
  
  geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, col="darkred")

p


# only use stand (kuvio) = 1; stand within which the plot centre lies

nfix1<- nfi9aoi[nfi9aoi$kuvio==1, ]
nrow(nfix1)
length(unique(nfix1$kaid))
length(unique(nfix1$kid))
# ok, now only unique ids


# kaid: actually concatenated from first four cols of pstorm inventory

nfix1$kaid
dat[c(1,7,13,19),1:4]
# kuv_lohmuo kuv_lohy kuv_lohx kuv_koeala
# region _ lat _ lon _ plot/subplot

# slots: X_XXX_XXX_XX
#install.packages("numform")
#library(numform)

# create kaid elements with correct padding with zeroes
dat[, id1:=kuv_lohmuo]
dat[, id2:=f_pad_zero(kuv_lohy, width = 3, pad.char = "0")]
dat[, id3:=f_pad_zero(kuv_lohx, width = 3, pad.char = "0")]
dat[, id4:=f_pad_zero(kuv_koeala, width = 2, pad.char = "0")]

# aand combine
dat[, kaid:=paste(id1, id2, id3, id4, sep="_")]
dat$kaid

pstorm_ids <- st_as_sf(dat, coords=c("x", "y"))

st_write(pstorm_ids, dsn="data/pstorm_idsadded_v0.1.gpkg", driver="GPKG")
st_write(aoi_concave_bfd, dsn="data/aoi_concave_bfd6km.gpkg", driver="GPKG")


# the pstorm nfi seems to sample only at a 12*12km grin (instead of the 6*6 grid of the regular nfi)
# this should be apparent in the kaid structure; basically filter out every second id in n/s and e/w directions.
# check this externally in qgis

# --> systematic naming of ids, just use only even kuv_lohy and kuv_lohx values


nfi9aoi_12kmgrid <- subset(nfi9aoi, lohx%%2==0 & lohy%%2==0)
nrow(nfi9aoi)
nrow(nfi9aoi_12kmgrid)
nfixx1 <- nfi9aoi_12kmgrid

xx <- 30
yy <- 50

# check some plots; note: just stand of plot centre (kuvio==1)

table(nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,]$keskilpm)
table(pstorm_ids[pstorm_ids$kuv_lohy==yy & pstorm_ids$kuv_lohx==xx & pstorm_ids$layer==1,]$d)

# dbhs match partially
# mostly, e.g. 26/50
# 28/50: one dbh27 plot missing in pstorm
# 30/50: one of each 24,25,30 missing in pstorm
# -- harvested?? 

nrow(nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,])
nrow(pstorm_ids[pstorm_ids$kuv_lohy==yy & pstorm_ids$kuv_lohx==xx & pstorm_ids$layer==1,])

# but a lot more rows/subplots in the nfi9 data

pstorm_ids[pstorm_ids$kuv_lohy==yy & pstorm_ids$kuv_lohx==xx & pstorm_ids$layer==1,]
nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,]

nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,]$kuvppa # should be (total) plot BA
nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,]$ppa1 # ?? N? seems to be very roughly related, but *10 and then always larger
nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,]$ppa2 # same (i.e. sum doesn't make sense either)
nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,]$ppa3


nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,]$paaplaji # should be main species (1=pine, 2=spruce, 3&4 birches)
nfixx1[nfixx1$lohy==yy & nfixx1$lohx==xx & nfixx1$kuvio==1,]$kuvppa # should be (total) plot BA

# this might take a while, convert to data.table
n9 <- data.table(nfixx1)
ps <- data.table(pstorm_ids)
n9[lohy==yy & lohx==xx & kuvio==1,]

# mark if plot is in pstorm
ids_in_ps<- ps[kuv_lohy==yy & kuv_lohx==xx & layer==1, kaid]
n9[lohy==yy & lohx==xx & kuvio==1, in_ps:=ifelse(kaid%in%ids_in_ps, T, F)]

n9[lohy==yy & lohx==xx & kuvio==1, .(in_ps, keskilpm, kuvppa)] # low bas with NA dbh not in pstorm; probably no damage expected/regeneration
# but also larger dimensions 

n9[lohy==yy & lohx==xx & kuvio==1, .(in_ps, keskilpm, kuvppa)]

# remove these from nfi9 data
nfix2 <- data.table(nfix1)
nfix3 <- nfix2[!kaid%in%dat[, kaid]]

nrow(nfix3)+nrow(dat)/6
nrow(nfix2)


ps[, length(unique(kaid))]
kaids_in_ps<- ps[, kaid]
n9[, sum(kaid%in%kaids_in_ps)] # still in there, overshoot due to multiple stands per plot?
n9[kuvio==1, sum(kaid%in%kaids_in_ps)] # yes
n9[kuvio==1, length(unique(kaid))]
n9.1<- n9[kuvio==1 & !kaid%in%kaids_in_ps]
nrow(n9.1)
ps[layer==1, table(Storm_inv_severity)]

ps[layer==1, hist(V_killedstorm, breaks=30, )]
ps[layer==1 & V_killedstorm>0, hist(V_killedstorm, breaks=30, )]
ps[layer==1 & V_killedstorm>0 & V_killedstorm<50 , hist(V_killedstorm, breaks=30, )]



ggplot(ps[layer==1], aes(x=V_killedstorm))+
  geom_histogram(binwidth=10)
ggplot(ps[layer==1 & V_killedstorm>0], aes(x=V_killedstorm))+
  geom_histogram(binwidth=10)

ggplot(ps[layer==1 & V_killedstorm>0 & V_killedstorm<=50], aes(x=V_killedstorm))+
  geom_histogram(binwidth=2, fill="lightgrey", col="darkgrey")+
  xlab("Volume of kiled trees, m3/ha")

ggplot(ps[layer==1 & V_killedstorm>0], aes(x=V_killedstorm))+
  geom_histogram(binwidth=10, fill="lightgrey", col="darkgrey")+
  xlab("Volume of kiled trees, m3/ha")

ggplot(ps[layer==1 & V_killedstorm>0 & V_killedstorm<=50], aes(x=V_killedstorm))+
  geom_histogram(binwidth=2, fill="lightgrey", col="darkgrey")+
  xlab("Volume of kiled trees, m3/ha")+
  ylab("N inventoried plots")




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

library(ggpubr)
vkilled_hists <- ggarrange(vkilled_hist_all, vkilled_hist_max50, ncol=1)
ggsave(vkilled_hists, file="plots/vkilled_hists.pdf", width=5, height=8)

nrow(ps[layer==1 & V_killedstorm==0])

1048/1717

plot(ps$Storm_inv_severity~ps$V_killedstorm)

ps[, mean(V_killedstorm), by=Storm_inv_severity]
# ok, so severity class 2 should provoke mgmt (spruce 10, pine 20m3 legal limit)
# class 1 might at least for spruce be (partialy) considered for mgmt
ps[Storm_inv_severity==1 & layer==1, hist(V_killedstorm)]

ps[Storm_inv_severity==1 & layer==1, hist(V_killedstorm)]
ps[Storm_inv_severity==1 & layer==1 & spec==1, hist(V_killedstorm)]
ps[Storm_inv_severity==1 & layer==1 & spec==2, hist(V_killedstorm)] # spruce: half over legal limit
# note: simplification, just looking at layer 1 species here...

st_area(aoi_concave_bfd2)/1000000


p <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2) +
   geom_sf(data=aoi_concave_bfd, col="darkblue", fill=NA) +
   #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  geom_point(data=dat[layer==1,], aes(x=x, y=y), shape=3, size=3,col="darkred", alpha=0.2)+
  
  xlim(190000, 500000) +
  ylim(6600000, 7050000)
p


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


kaids_in_ps<- ps$kaid

nrow(n9)

nrow(n9[!kaid%in%kaids_in_ps,])

n9ss <- n9[!kaid%in%kaids_in_ps & kuvio==1,]

nrow(n9ss)
n9ss_sf <- st_as_sf(n9ss)





### 




thresh <- 0
map_intensity_add <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2, ) +
  geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_sf(data=n9ss_sf, aes(colour = "nodinv", show.legend = 3), , shape=3, size=1.2, alpha=0.3) +
  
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

hist(ps[layer==1, DevClass])
hist(n9ss$kehluo)

ps[, length(unique(kaid))]
n9ss[, length(unique(kaid))]


n9ss[, clusterid:=paste(lohx, lohy, sep="_")]
n9ss[, n_devclass56:=sum(kehluo%in%c(5,6)), by=clusterid]
n9ss[, n_devclass48:=sum(kehluo%in%c(4:8)), by=clusterid]

n9ss[clusterid=="26_40"][1:20,]

(n9ss[, mean(n_devclass56), by=clusterid])

n9ss[, .(mean(n_devclass56), in_ps), by=clusterid][, 2:3]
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

clusterids_in_ps <- ps[, unique(clusterid)]

n9ss[, cluster_in_ps:=ifelse(clusterid%in%clusterids_in_ps, T, F)]

table(n9ss[cluster_in_ps==T, mean(n_devclass56_allcohorts), by=clusterid]$V1)
# 10 clusters that should have been included based on non-ps plots only
# i.e. the cluster was ps-inventoried, and the remaining non-inventoried ones would still justify the getting there
# i.e. they were probably dropped due to accessibility [or: CC in between?]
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







#### DEVELOPMENT CLASS NAs ####
# 54% of plots have NAs for development class
# note: even temporarily unstocked stands should have this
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



n9ss[, table(check_clselec)]

n9ss_sf2 <- st_as_sf(n9ss)
st_write(n9ss_sf2, dsn="data/nfi9_preselect_checkselection.gpkg", driver="GPKG", delete_dsn=T)

n9ss2 <- n9ss[maaluo==1, ]
nrow(n9ss2)

n9ss2[, hist(kehluo)]
n9ss2[, hist(j2kehluo)]

names(ps)
ps[, hist(kuv_paatyy)]
ps[, hist(DevClass)]

n9kaids<- unique(n9ss2$kaid)
length(n9kaids)
pskaids<- unique(ps$kaid)
length(pskaids)

sum(pskaids%in%n9kaids)





library(stringr)

n9ss2[, year1:=str_sub(pvm,-2,-1)]
unique(n9ss2$year1)


ps[, year1:=str_sub(pvm,-2,-1)]
unique(ps$year1)

