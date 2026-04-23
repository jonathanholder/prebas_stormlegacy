library(sf)
library(data.table)
library(ggthemes)
library(ggspatial)
library(ggplot2)
library(stringr)
library(randomForest)

# read nfi
nfi9<- read.delim2("/projappl/project_2000994/snow-wind-reanalysis/data/vmi9_kuv.dat", sep=" ")







nfi <- data.table(nfi9)


# check structure
# spatially unique rows?
head(nfi)
nfi[, pseudoID:=paste0(pkoonim, "_", ikoonim)]
nrow(nfi)
nfi[, length(unique(pseudoID))]
# -- no. get back to that later
#nfi[duplicated(pseudoID)==T,]

nfi[, length(unique(kaid))]
nfi[, length(unique(kid))]
# convert to sf
nfi9_sf <- st_as_sf(nfi, coords=c("ikoonim", "pkoonim"))
st_crs(nfi9_sf) <- 2393#4326
## ATTENTION: CRS NOT EXACTLY CORRECT!(?)

# read FI borders
fi <- st_read("adddata/fi_border_nosea.gpkg")
fi2<- st_transform(fi, st_crs(nfi9_sf))

## read AOI polygon
aoi <- st_read("adddata/aoi_prelim.gpkg")
aoi<- st_transform(aoi, st_crs(nfi9_sf))







# subset for aoi
nfi_aoi <- st_filter(nfi9_sf, aoi)

p <- ggplot()+ 
  coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 6800000) ) +
  geom_sf(data=fi2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  geom_sf(data=nfi_aoi, col="darkgreen", alpha=0.2, shape=3)+
  geom_sf(data=aoi, col="darkred", fill=NA) 
p
#ok

# convert to dt
nfiss <- data.table(nfi_aoi)
head(nfiss)
nfiss[800:810,]

# get year
nfiss[, year1:=as.numeric(str_sub(pvm,-2,-1))]
nfiss[, unique(year1)]
nfiss[, year:=ifelse(year1>0, year1+1900, 2000)]
nfiss[, unique(year)]
nfiss$year1 <- NULL


nrow(nfiss)
nfiss[800:810,]
nfiss[, range(d13ika, na.rm=T)]
nfiss[, hist(d13ika, na.rm=T)]
# d13ika: age at breast height?

names(nfiss)
# species; probably the cohort in mgmt focus
nfiss[, .(paaplaji, sivplaji1, sivplaji2)]
nfiss[, hist(as.numeric(paaplaji), breaks=10)]
nfiss[, hist(as.numeric(sivplaji1), breaks=10)]
nfiss[, hist(as.numeric(sivplaji2), breaks=10)]


# height: mean height in dm, but this is too low, max 15m, few over 8m??
nfiss[, hist(keskipit)]
nfiss[, range(keskipit, na.rm=T)]
# weird, doesn't make sense to record this only for small trees? Technical limitations, so all modelled??
# UPDATE: same in mikko's pre-processing scritp for the post-storm inventory. random forest height model used there

# dbh
nfiss[, hist(keskilpm)]
nfiss[, range(keskilpm, na.rm=T)]
# mean dbh; seems reasonable, but definitely not in line with mean height; min dbh 5


# sitetype
nfiss[, hist(kaspai)]
nfiss[, range(kaspai, na.rm=T)]

# korkeus -- height absl? tree height?
nfiss[, hist(korkeus)]
# would be in the right order of magnitude if it's in cm, but unlikely



# maaluo -- forest land classification (productive, less productive, barren etc?)
nfiss[, unique(maaluo)]
nfiss[, hist(as.numeric(maaluo))]

# paatyy = site type? 
names(nfiss)
nfiss[, unique(paatyy)]
nfiss[, hist(as.numeric(paatyy))]
# just 1:4, that doesnÄt really fit, does it?


# kaspai: seems to be site type
names(nfiss)
nfiss[, range(kaspai, na.rm=T)]
nfiss[, hist(kaspai)]
# 1:7, distribution seem s reasonable


# put together simplified data.table for overview

dt <- data.table(id=1:nrow(nfiss)) 

dt[, sitetype:=nfiss[, kaspai]]
dt[, dbh_mean:=nfiss[, keskilpm]]
dt[, l1_spec:=nfiss[, paaplaji]]
dt[, l2_spec:=nfiss[, sivplaji1]]
dt[, l2_spec:=nfiss[, sivplaji2]]
dt[, h:=nfiss[, keskipit]]
dt[, dbh_mean]

# hrm. when there's a dbh, there's no h.
any(!is.na(dt[!is.na(dbh_mean), h]))



sum(is.na(dt$h))/nrow(dt)
# 14% with h
sum(is.na(dt$dbh_mean))/nrow(dt)
# 48% with dbh


names(nfiss)
# species proportion (based on what?)
nfiss[, table(paaplajios)]
nfiss[, table(sivplaji1os)]
nfiss[, table(sivplaji2)]
dt[, l1_prop:=nfiss[, paaplajios/10]]
dt[, l2_prop:=nfiss[, sivplaji1os/10]]
dt[, l3_prop:=1-l1_prop-l2_prop]

dt[, hist(l1_prop)]
dt[, hist(l2_prop)]
dt[, hist(l3_prop)]



names(nfiss)

# BA??
# ppa1"          "ppasij1"       "ppa2"         
# [113] "ppasij2"       "ppa3"          "ppasij3"       "kuvppa"        "j2ppa"    

nfiss[, hist(kuvppa)] #total ba?

# in mikko's preproc: kuvppa-ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa)





nfiss[, hist(ppa1)]
nfiss[, hist(ppa2)]
nfiss[, hist(j2ppa)]
nfiss[, range(as.numeric(ppasij2), na.rm=T)]



# mikkos random forest height model
load("/projappl/project_2000994/snow-wind-reanalysis/data/height.model.rf.RData")
# inputs required:
# pit.rf = randomForest(H ~ D + log(D+1) + kuv_maaluo + kuv_paatyy +
#                        kuv_kaspai + y + kuv_kuvppa + Species, data = vmi2)

# maaluo: land class (?)
# paatyy: 1:4, dunno.
# kaspai: site type (pretty sure)

# y: range(nfi9$pkoonim)

# ppa: BA (possibly with a reduction, see above) 

# give it.a try
out <- data.table(D=seq(0,38,2), kuv_maaluo=rep(1,20), kuv_paatyy=rep(1,20), kuv_kaspai=rep(1,20), y=rep(6632250,20), kuv_kuvppa=rep(23,20), Species=rep(2,20))



## Predict heigths with RF
preds = predict(pit.rf, newdata=out, type="response")
plot(out$D, preds, col=factor(out$Species))



out[, Hpredicted_rf:=preds]
out[Layer == 1, plot(out$H, preds, col=factor(out$Species))]

## RF model overestimates at zero, return to prebas defaults
plot(out$D, out$Hpredicted_rf, col=factor(out$Species), xlim=c(0,4), ylim=c(0,7))
out[D<0.5, Hpredicted_rf:=1.5]
plot(out$D, out$Hpredicted_rf, col=factor(out$Species), xlim=c(0,4), ylim=c(0,7))
out[D == 0, Hpredicted_rf:=0]


# seems to work.
# so I can put together something roughly working, though with a single DBH, and just species' BA proportions
# This might be a bit problematic: competition based mainly on height ranking, and h is here always calculated from identical dbhs, so the height modelling has a decisive effect on the competition processes...

# need to check the NFI data structure: just half with dbh, doubt the rest is at regeneration phase. Consult somebody who has a clue.


## HERE 27/02/23





