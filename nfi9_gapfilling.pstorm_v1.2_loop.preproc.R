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


#st_area(aoi_concave_bfd2)/1000000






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

library(mapview)
mapview(aoi_concave_bfd2)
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
 nrow(nfi9aoi)
 nrow(nfi9aoi_12kmgrid)
 nfi9aoi_12kmgrid
 2+2
 
# Re-establish n9 here
#length(unique(ps$kaid))

# ATTENTION: change id to actual n of plots 
# 1681 vs 1717 in original dataset, excluded some plots in the archipelago, see above

setkey(ps, kaid, layer)
length(unique(ps$id))
range(ps$id)

ps[, id:=rep(1:(nrow(ps)/6), each=6)]


fwrite(ps, file="data/poststorminv_addvars_n=1681_v0.1.csv")

