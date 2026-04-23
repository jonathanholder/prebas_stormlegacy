

RprebassoFolder = "/projappl/project_2000994/Rpackages/Rprebasso_master"
.libPaths(c(RprebassoFolder,
            "/projappl/project_2000994/Rpackages/project_rpackages",
            .libPaths()))
 
library(Rprebasso)

.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
#source("r/removals_kokem_from.stats.R")
library(data.table)
library(ggthemes)
library(ggspatial)
library(ggplot2)
library(concaveman)
library(units)
library(terra)
library(numform)
library(stringr)
library(ggpubr)
library(sf)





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

#### EXCLUDE PLOTS IN S-W ARCHIPELAGO ####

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
ps[, clusterid:=paste(kuv_lohmuo,kuv_lohx, kuv_lohy, sep="_")]
pssf <-  transform(st_as_sf(ps, coords=c("x_nfi9", "y_nfi9"), crs=2393), st_crs(nfi9_sf))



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
st_write(aoi_concave_bfd2, dsn="data/aoi_concave_bfd2.gpkg", driver="GPKG")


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

########################
# Re-establish n9 here
#####################
n9 <- data.table(nfi9aoi_12kmgrid)
n9[, year:=as.numeric(str_sub(pvm,-2,-1))+1900]







#######################################
######## EARLY 2026 BA CHECKING #######
#######################################

# kaid can be retrieved from protected areas table:

pareatab<- fread("data/protectedareas_idtab.csv") 
prun_kaids<- pareatab[, kaid]

n9_used<- n9[kaid%in%prun_kaids,] #subset for used kaids
dim(n9_used)
str(n9_used)


n9_used[,length(unique(kaid))] #ok, correct nsites

setkey(n9_used, kaid)
setkey(pareatab, kaid)
n9_used[,length(unique(kaid))]
n9_used[kuvio==1, sum(kuvppa, na.rm=T), by=kaid] # kuvio = stand at plot (within certain distance from center); 1 = stand the center lies in, only one used here
n9_rawbas <- n9_used[kuvio==1, sum(kuvppa, na.rm=T), by=kaid] # sum up ba by kaid


bacomptab0<- pareatab[, .(kaid, id)]
bacomptab <- bacomptab0[n9_rawbas,] # combine
setnames(bacomptab, "V1", "ba_nfi")

# get example output

# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinbug.fxd_7re10ru_dharv0.9_mreactTRUE_run1.Rdata")
# moutxx
# 
# source("r/functions.R")
# source("r/functions_brosock.R")
# mx<- mout_to_dt(1:43, moutxx)

# well, rather init, that should be identical, untampered with by yos1 mort, mgmt, growth


load("data/multiInitVar_ps.gf_v0.2.Rdata") #multiInitVarX; v0.2 includes regrowth layer species indication; should work without disturbance as well, then nothing gets introduced in that layer and it stays empty (to check)


ba_inittab <- data.table(id=1:2616, ba_init=rowSums(multiInitVarX[,"ba",]))
sx=2300
ba_inittab[sx,]
multiInitVarX[sx,"ba",]



setkey(ba_inittab, id)
setkey(bacomptab, id)



batab <- bacomptab[ba_inittab,] # combine
ggplot(batab, aes(x=ba_nfi, y=ba_init, col=id))+
  geom_point()

batab[, source:=ifelse(id<=1681, "ps", "gf")]
ggplot(batab, aes(x=ba_nfi, y=ba_init, col=source))+
  geom_point()


# ok, looks like an absolute missmatch of allocation within the plots not included in the post-storm inventory.
# check that this is not a mix-up in the checking procedure!

p_ba_nfi<- ggplot(batab, aes(x=ba_nfi))+
  geom_histogram(binwidth=1)

p_ba_init<- ggplot(batab, aes(x=ba_init))+
  geom_histogram(binwidth=1)

library(ggpubr)

ggarrange(p_ba_nfi, p_ba_init)
# looks very similar
sx <- 2000
kx<- pareatab[id==sx, kaid]
multiInitVarX[sx,,]
n9[kaid==kx, .(kuvppa)]




n9[kaid=="1_030_046_09", kehluo]


plot(multiInitVarX[,"ba",1]~multiInitVarX[,"dbh",1])

plot(multiInitVarX[,"h",1]~multiInitVarX[,"dbh",1])
plot(multiInitVarX[,"ba",1]~multiInitVarX[,"h",1])




# at least at young ages no missmatches, thereafter no clear pattern, but that could be ok
# check consistency of dbh?


sx <- 2555
kx<- pareatab[id==sx, kaid]
multiInitVarX[sx,,]
n9[kaid==kx, .(kuvppa)]#ba
#n9[kaid==kx, .(keskilpm)]#dbh

# doesn't seem to match at all


# next step: try to find matches by variables

ggplot(batab, aes(x=ba_nfi, y=ba_init, col=source, label=id))+
  geom_text()


sx <- 2539
kx<- pareatab[id==sx, kaid]
multiInitVarX[sx,,]
n9[kaid==kx, kuvppa]# total ba
# getback
n9[keskilpm == 28 & kuvppa == 37, paaplaji]# both spruce dominated
n9[keskilpm == 28 & kuvppa == 37, sivplaji1os]# both with some pine


# getback

sx <- 2422 # some deviating site id
kx<- pareatab[id==sx, kaid]
multiInitVarX[sx,,]
n9[kaid==kx, kuvppa]# total ba: not matching
n9[keskilpm == 32 & kuvppa == 38, ]# just one match
n9[keskilpm == 32 & kuvppa == 38, kaspai]# sitetype
kaidx<- n9[keskilpm == 32 & kuvppa == 38, kaid]

pareatab[kaid==kaidx, ]
idx<- pareatab[kaid==kaidx, id]
pareatab[id==idx, ]
multiInitVarX[idx,,]


load("data/siteInfo_ps.gapf_v0.1.Rdata") #siteInfoX #retrieved
siteInfoX[sx,]
siteInfoX[idx,]
# site 2422 in init seems to stem from 2435 in raw nfi data. in general not a problem (besides possibly the missmatc with disturbance, that is spatially explicit), and protected areas); important: missmatch with sitetype??



n9_st<- n9_used[, max(kaspai, na.rm=T), by=kaid]# sitetype
setnames(n9_st, "V1", "sitetype_n9")
si_st<- siteInfoX[,3]
setkey(batab, id)
batab[, sitetype_si:=si_st]
setkey(batab, kaid)
setkey(n9_st, kaid)


testtab<- batab[n9_st, ]
ggplot(testtab, aes(x=sitetype_si, y=sitetype_n9, col=source, label=id))+
  geom_text()

testtab[id==sx | id==idx,]

testtab[sitetype_n9>5, sitetype_n9:=5]

testtab[order(sitetype_n9), mean(ba_nfi), by=sitetype_n9]
testtab[order(sitetype_si), mean(ba_init), by=sitetype_si]

testtab[source=="gf" & ba_nfi>10, mean(ba_nfi), by=sitetype_n9]
testtab[order(sitetype_si), mean(ba_init), by=sitetype_si]




si_st<- siteInfoX[,3]
setkey(batab, id)
batab[, sitetype_si:=si_st]
setkey(batab, kaid)
setkey(n9_st, kaid)







testtab[order(source, sitetype_n9), mean(ba_nfi), by=.(source, sitetype_n9 )]
testtab[order(source, sitetype_si), mean(ba_init), by=.(source, sitetype_si)]

testtab[,mean(ba_nfi)]
testtab[,mean(ba_init)]

#####
n9_dbh<- n9_used[, max(keskilpm, na.rm=T), by=kaid]# sitetype
setnames(n9_dbh, "V1", "dbh_n9")
init_dbh<- apply(multiInitVarX [,"dbh",], 1, max)
setkey(testtab, id)
testtab[, init_dbh:=init_dbh]
setkey(testtab, kaid)
setkey(n9_dbh, kaid)


testtab<- testtab[n9_dbh, ]

ggplot(testtab, aes(x=dbh_n9, y=init_dbh, col=source, label=id))+
  geom_text()

#####
ggplot()+
  geom_point(data=testtab, aes(x=ba_nfi, y=dbh_n9), alpha=0.1, size=2)+
  geom_point(data=testtab, aes(x=ba_init, y=init_dbh), alpha=0.1, size=2, shape=3, col="red")

#####
ggplot()+
 # geom_point(data=testtab, aes(x=ba_nfi, y=dbh_n9), alpha=0.1, size=2)+
  geom_point(data=testtab, aes(x=ba_init, y=init_dbh), alpha=0.1, size=2, col="red")+
  geom_smooth(data=testtab, aes(x=ba_init, y=init_dbh), method="lm")+
  
  facet_grid(~source)

ggplot()+
  geom_point(data=testtab, aes(x=ba_nfi, y=dbh_n9), alpha=0.1, size=2)+
  geom_smooth(data=testtab, aes(x=ba_nfi, y=dbh_n9), method="lm")+
  
  #geom_point(data=testtab, aes(x=ba_init, y=init_dbh), alpha=0.1, size=2, col="red")+
  facet_grid(~source)



######## ok, this is extremely inconsistent. init dbh and ba do not have anything to do with each other????
#
#check in output
load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_ccarea_unlim_krein1.5_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
moutxx

source("r/functions.R")
source("r/functions_brosock.R")
mx<- mout_to_dt(1:43, moutxx)

bax<- mx[year==1, sum(BA), by=site]$V1
dbhx<- mx[year==1, max(D), by=site]$V1
dba<- data.table(site=1:2616, ba=bax, dbh=dbhx)

ggplot(dba, aes(x=dbh, y=ba, label=site))+
  geom_text()



ba.init<- rowSums(multiInitVarX[,"ba",])
dbh.init<- apply(multiInitVarX[,"dbh",], 1, max)
siteInfoX[,3]
dbatab<- data.table(site=1:2616, ba_mout=bax, dbh_mout=dbhx, ba_init=ba.init, dbh_init=dbh.init, sitetype=siteInfoX[,3])


ggplot(dbatab, aes(x=dbh_mout, y=ba_mout, label=site))+
  geom_text()
ggplot(dbatab, aes(x=dbh.init, y=ba_init, label=site))+
  geom_text()

# init & mout consistent. lump of low b stands with considerable dbh. 


ggplot()+
  geom_text(data=dbatab, aes(x=dbh.init, y=ba_init, label=site), alpha=0.1)+
  geom_text(data=n9, aes(x=keskilpm, y=kuvppa, label=kaid), alpha=0.1, col="red")

ggplot()+
  geom_point(data=dbatab, aes(x=dbh.init, y=ba_init, col="init"), alpha=0.2)+
  geom_point(data=n9, aes(x=keskilpm, y=kuvppa, col="nfi"), alpha=0.2, shape=3, size=3)



ggplot()+
  geom_point(data=dbatab, aes(x=dbh.init, y=ba_init, col="init"), alpha=0.2)+
  facet_grid(~sitetype)


p_d.ba_init<- ggplot()+
  geom_point(data=dbatab, aes(x=dbh.init, y=ba_init, col="init"), alpha=0.2)+
  facet_grid(~sitetype)+
  xlim(0,50)+
  ylim(0,50)

n9.2 <- n9
n9.2[kaspai>5, kaspai:=5]
n9.2[is.na(kaspai), kaspai:=5]

p_d.ba_nfi<- ggplot()+
  geom_point(data=n9.2, aes(x=keskilpm, y=kuvppa, col="nfi"), alpha=0.2)+
facet_grid(~kaspai)+
  xlim(0,50)+
  ylim(0,50)

p_ba.dbh_nfi.init <- ggarrange(p_d.ba_nfi, p_d.ba_init, nrow=2 )
ggsave(p_ba.dbh_nfi.init, file="plots/manual/p_ba.dbh_nfi.init.pdf", width=16, height=9)


# look at dbh/h relationship over time
yxs=c(1,20,40,60,80,100)
ggplot(mx[year%in%yxs, .(max(H), max(D)), by=.(year, site)], aes(x=V1, y=V2))+
  geom_point(alpha=0.2)+
  facet_wrap(~year)
# interesting, but of course heavily influenced by harvest level/accumulation


# ggplot(mx[year%in%yxs, .(max(H), sum(BA)), by=.(year, site)], aes(x=V1, y=V2))+
#   geom_point(alpha=0.2)+
# geom_abline(
#     data = lines,
#     aes(slope = slope, intercept = intercept),
#     linetype = "dashed",
#     color = "blue"
#   ) +
#   facet_wrap(~year)
#   


### calculate lower thin lim
#pTapio[3,1,1,5:8] <- c(0.0136,-0.8275,16.8331,-86.8898)

tapiothinlim <- function(hmin=12, hmax=22, p1=0.0136,p2=-0.8275,p3=16.8331,p4=-86.8898){
  # 
  thinlim <- data.table(h=hmin:hmax)
  thinlim[, balim:=p1*h^3+p2*h^2+p3*h+p4]
  return(thinlim)
}
thinlim<- tapiothinlim()

thinlim2 <- rbind(thinlim,thinlim, thinlim, thinlim, thinlim, thinlim) 
thinlim2[, year:=rep(yxs, each=length(12:22))]
p_h.ba_thinlims_6slice<- ggplot()+
  geom_point(data=mx[year%in%yxs, .(max(H), sum(BA)), by=.(year, site)], aes(x=V1, y=V2),alpha=0.2)+
  geom_line(data=thinlim2, aes(x=h, y=balim), col="magenta", linewidth=1.5)+
  facet_wrap(~year)+
  xlab("heigth (m)")+
  ylab("BA (m2)")
p_h.ba_thinlims_6slice
ggsave(p_h.ba_thinlims_6slice, file="plots/manual/p_h.ba_thinlims_overtime_krein1.5_nocclim_dhl7.pdf", width=16, height=9 )# 

  

disttab <- fread("data/disttab_v0.1.csv")

moutxx



ggplot()+
  geom_point(data=dbatab, aes(x=dbh.init, y=ba_init, col="init"), alpha=0.2)+
  geom_point(data=n9, aes(x=keskilpm, y=kuvppa, col="nfi"), alpha=0.2, shape=3, size=3)





#########
ggplot(batab, aes(x=ba_nfi, y=ba_init, col=source, label=id))+
  geom_text()
n9 <- n9_used[kuvio==1,]
sx <- 2374 # some deviating site id
kx<- pareatab[id==sx, kaid]
multiInitVarX[sx,,]
n9[kaid==kx, kuvppa]# total ba: not matching
n9[keskilpm == 23 & kuvppa == 43, ]# just one match
n9[keskilpm == 23 & kuvppa == 43, kaspai]# sitetype
siteInfoX[sx,"siteType"]

kaidx<- n9[keskilpm == 23 & kuvppa == 43, kaid]



ggplot(batab, aes(x=ba_nfi, y=ba_init, col=source, label=id))+
  geom_text()
sx <- 2178 # some deviating site id
kx<- pareatab[id==sx, kaid]
multiInitVarX[sx,,]
n9[kaid==kx, kuvppa]# total ba: not matching
n9[kaid==kx, keskilpm]# total ba: not matching
n9[keskilpm == 23 & kuvppa == 43, ]# just one match
n9[keskilpm == 23 & kuvppa == 43, kaspai]# sitetype

multiInitVarX[,]

testtab[ba_init==43,]
multiInitVarX[2374,,]
siteInfoX[2374,] # correct match (ba, d, sitetype)



sx <- 2185 # some deviating site id
kx<- pareatab[id==sx, kaid]
multiInitVarX[sx,,]
n9[kaid==kx, kuvppa]# total ba: not matching
n9[kaid==kx, keskilpm]# total ba: not matching
n9[keskilpm == 17 & kuvppa == 44, ]# just one match
n9[keskilpm == 23 & kuvppa == 43, kaspai]# sitetype

multiInitVarX[,]

testtab[ba_init==43,]
multiInitVarX[2374,,]
siteInfoX[2374,] # correct match (ba, d, sitetype)
testtab[ba_init==43,]

ggplot(testtab, aes(x=ba_init, d)





n9[keskilpm == 29 & kuvppa == 18, kaid]# just one match

pareatab[kaid=="2_022_060_05", id]
pareatab[kaid=="2_026_044_10", id]

siteInfoX[sx,"siteType"]




kaidx<- n9[keskilpm == 23 & kuvppa == 43, kaid]





pareatab[kaid==kaidx, ]
idx<- pareatab[kaid==kaidx, id]
pareatab[id==idx, ]
multiInitVarX[idx,,]



#######




# var list
# kuvppa    total ba
# j2ppa     secondry cohort ba (if applicable, otherwise NA)
# keskilpm  mean dbh
# 

#

gfdat<- fread("/scratch/project_2000994/jholder/reswp2_25/data/ba_checking/gfdat_laststage_v0.1.csv")

gfdat
gfdat[kaid==kx, ba]
multiInitVarX[sx,,]


ps2 <- ps[kaid%in%pareatab[, kaid],]
length(unique(ps2$id)) #just checking, fine!


#######################################
######## /// EARLY 2026 BA CHECKING #######
#######################################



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


# first: check in qgis that the clusters are now really matching
st_write(n9sf, dsn="data/nfi9_subset_gapfilldist_pre.gpkg", driver="GPKG", delete_dsn=T)
st_write(pssf, dsn="data/pstorm_nfi9coords_gapfilldist_pre.gpkg", driver="GPKG", delete_dsn=T)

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

st_write(cc2, dsn="data/nfi9_clustercentroids_v0.1.gpkg", driver="GPKG", delete_dsn=T)

##### double-checked in qgis, all centroids are reasonable, and the pstorm plots are now alligned with the nfi plots in the cluster pattern.

cluster_bfd<- st_buffer(cc2, 20000) # aim: select closest 8 clusters; theoretical distance between diagonal plots ~17km, to the second closest in ordinal directions 24, so 20 should be fine
#plot(cluster_bfd)

pssf<- st_transform(pssf, st_crs(n9sf)) #ps still in 2393
psinbuf<- st_intersects(cluster_bfd, pssf)


#### GAPFILLING LOOP ####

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
  psx2<- psx1[cohort_damaffected==T, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=maxdevclass]# a bit awkward, >=0 is total number, difficult to get otherwise; note: this considers stand-level V_killedstorm in all three layers of the larger devclass cohort, but as it's a ratio, that's fine.
  
  
  setnames(psx2, "V1", "gapf_distprob", skip_absent=TRUE)
  psx2
  
  #psx1[DevClass==6, V_killedstorm]
  
  
  #psx1[layer==1, mean(V_killedstorm[V_killedstorm>0]), by=.(Species, DevClass)]$V1# mean damaged volume (of damaged plots only) per ba (to scale V to BA in additional plots
  
  #  psx2$gapf_v_per_ba_dam <- psx1[layer==1, ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]$V1# mean damaged volume (of damaged plots only) per ba (to scale V to BA in additional plots
  
  ## UPDATE: conversion of the above: 
  ## UPDATE 2: replaced by bit further below to base the dist vol / ba only on disturbed plots
  #psx2$gapf_v_per_ba_dam <- psx1[cohort_damaffected==T, ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]$V1# mean damaged volume (of damaged plots only) per ba (to scale V to BA in additional plots)
  
  #######################
  ## UNDER CONSTRUCTION ##
  ##########################  
  # problem: as it is now, the mean vkilled/ba is based on all stands within a clusters' buffer, also those with no disturbance.
  #   # but those are already covered by the share/sampling procedure, so the vkilled/ba var should only consider disturbed plots
  #   psx2$gapf_v_per_ba_dam <- psx1[cohort_damaffected==T, ifelse(mean(V_killedstorm)==0, 0, 99), by=DevClass]$V1
  #   psx2$gapf_v_per_ba_dam <- psx1[cohort_damaffected==T & V_killedstorm>0, mean(V_killedstorm/BA_layer_tot), by=DevClass]$V1
  #   psx1[cohort_damaffected==T, ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]
  #                                  
  #                                  ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]$V1# mean damaged volume (of damaged plots only) per ba (to scale V to BA in additional plots)
  #   
  # # psx2$gapf_v_per_ba_dam <- 0
  # psx2$gapf_v_per_ba_dam <- psx1[cohort_damaffected==T & V_killedstorm>0, mean(V_killedstorm/BA_layer_tot), by=DevClass]$V1
  # 
  #   
  #   psx2$gapf_v_per_ba_dam <- psx1[cohort_damaffected==T, ifelse(mean(V_killedstorm)==0, 0, mean(V_killedstorm/BA_layer_tot)), by=DevClass]$V1# mean damaged volume (of damaged plots only) per ba (to scale V to BA in additional plots)
  #   psx1[cohort_damaffected==T , V_killedstorm]
  #   
  
  ####
  # psx2$gapf_v_per_ba_dam <- NULL
  # psx2
  psxx <- psx1[cohort_damaffected==T & V_killedstorm>0, mean(V_killedstorm/BA_layer_tot), by=maxdevclass]
  setkey(psxx, maxdevclass)
  setkey(psx2, maxdevclass)
  
  psx3 <- psxx[psx2]
  setnames(psx3, "V1", "gapf_v_per_ba_dam")
  psx3[is.na(gapf_v_per_ba_dam), gapf_v_per_ba_dam:=0]
  
  #######################
  ## /UNDER CONSTRUCTION ##
  ##########################  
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
  #setnames(psx3, "DevClass", "maxdevclass")
  setkey(n9_clustx3, maxdevclass)
  setkey(psx2, maxdevclass)
  n9_clustx4 <- psx3[n9_clustx3,]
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
  print(paste0("cluster ", clusteridx, " done, time elapsed: ",  round(Sys.time()-s,2)))
  
  # n9_clustx4[, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled, ba_tot, paaplaji)]
  # n9[clusterid==clusteridx, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled, ba_tot, paaplaji)]
  
}

#### END LOOP ####
#### CHECKING GAPFILLING RESULTS ####


n9[, hist(gapf_vkilled)]
n9[, sum(is.na(gapf_vkilled))]
n9[, gapf_vkilled]


n9[is.na(gapf_vkilled), gapf_vkilled:=0]
n9[is.na(gapf_distprob), gapf_distprob:=0]

# gapf_by_dclass <- n9[, mean(gapf_distprob, na.rm=T), by=maxdevclass]
# setnames(gapf_by_dclass, "V1", "mean_distprob")
# 
# gapf_by_dclass$n_tot <- n9[, sum(gapf_vkilled>=0), by=maxdevclass]$V1
# gapf_by_dclass$n_dist <- n9[, sum(gapf_vkilled>0), by=maxdevclass]$V1
# gapf_by_dclass[,sharedistsampled:=n_dist/n_tot]
# 
# 
# 

#n9[maxdevclass==6, .(gapf_distprob, gapf_distsampled, gapf_v_per_ba_dam, gapf_vkilled)]

# GAPFILLINGF NFI9 SUMMARY

setkey(n9, maxdevclass)
gapf_by_dclass <- n9[maxdevclass>3, mean(gapf_distprob, na.rm=T), by=maxdevclass]
setnames(gapf_by_dclass, "V1", "gapf_mean_distprob")

#gapf_by_dclass <- gapf_by_dclass[maxdevclass>3,]

gapf_by_dclass$gapf_n_tot <- n9[maxdevclass>3, sum(gapf_vkilled>=0), by=maxdevclass]$V1
gapf_by_dclass$gapf_n_dist <- n9[maxdevclass>3, sum(gapf_vkilled>0), by=maxdevclass]$V1
gapf_by_dclass[,gapf_sharedistsampled:=gapf_n_dist/gapf_n_tot]

gapf_by_dclass$gapf_vkilled_mean <- n9[gapf_vkilled>0, mean(gapf_vkilled), by=maxdevclass]$V1
gapf_by_dclass$gapf_vkilled_median <- n9[gapf_vkilled>0, median(gapf_vkilled, na.rm=T), by=maxdevclass]$V1
setkey(gapf_by_dclass, maxdevclass)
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
fwrite(gapfilling_resoverview_out, "data/gapfilling_resoverview_out1.csv")

# VARIATION IN GAPPFILLING RESULTS
# due to sampling procdure, the gapfilling leads to variation in total damaged volume
# check that with 10 runs

for(runX in c(1:10)){
  #runX <- 1
  gapfX <- fread(paste0("data/gapfilling_resoverview_out", runX, ".csv"))
  gapfX[, run:=runX]
  if (runX==1){
    gapf_all <- gapfX
  }
  else{
    gapf_all <- rbind(gapf_all, gapfX)
  }
}

gapf_all[, vkilled_abs:=gapf_vkilled_mean*gapf_n_dist]
vkilled_total<- gapf_all[, sum(vkilled_abs), by=run]
vkilled_total
ggplot(data=vkilled_total, aes(x=V1))+
  geom_histogram(binwidth=10)+
  xlab("killed vol (m3)")
hist(vkilled_total$V1)
mean(vkilled_total$V1)
median(vkilled_total$V1)

gapf_all[maxdevclass==6, .(gapf_n_dist, gapf_vkilled_mean)]

gapf_all[run==6, ]

ps[layer==1, sum(V_killedstorm)]
n9[, sum(gapf_vkilled)]

table(n9[, maxdevclass])

#### PLOTTING GAPFILLING MAPS ####

n9sf2 <- st_as_sf(n9)
pssf2 <-  transform(st_as_sf(ps, coords=c("x_nfi9", "y_nfi9"), crs=2393), st_crs(n9sf))




# DISTURBANCE MAP: POST-STORM INVENTORY & GAPFILLING
thresh <- 0
map_intensity_gapf2 <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2) +
  geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
  geom_sf(data=pssf2[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
  geom_sf(data=pssf2[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
  geom_sf(data=n9sf2[n9sf2$gapf_vkilled<=0,], aes( col="nodist_gapf"), shape=17, alpha=0.3)+
  geom_sf(data=n9sf2[n9sf2$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=17, alpha=0.3)+
  
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
  #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
  
  
  xlim(185000, 500000) +
  ylim(6600000, 7050000)+
  scale_colour_manual(values=c(nodist="green", dist="magenta", nodist_gapf="cyan", dist_gapf="orange"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+  
  #  scale_shape_manual(values=c(nodist=16, dist=16, nodist_gapf=19, dist_gapf=19), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
  
  scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
  ylab("")+
  xlab("")+
  ggtitle("Post-storm inventory: disturbance intensity")+
  theme(legend.position="bottom", legend.direction="vertical")

map_intensity_gapf2

#ggsave(map_intensity_gapf2, file="plots/map_distintens_gapf_v0.2.3.pdf", height=7, width=4.2)

#max(pssf2$V_killedstorm)



# DISTURBANCE MAP: GAPFILLING, ALL DEVCLASSES
map_intensity_gapfonly <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2) +
  geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
  # geom_sf(data=pssf2[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
  #  geom_sf(data=pssf2[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
  geom_sf(data=n9sf2[n9sf2$gapf_vkilled<=0,], aes( col="nodist_gapf"), shape=19, alpha=0.3)+
  geom_sf(data=n9sf2[n9sf2$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=19, alpha=0.3)+
  
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
  #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
  
  
  xlim(185000, 500000) +
  ylim(6600000, 7050000)+
  scale_colour_manual(values=c(nodist_gapf="green", dist_gapf="magenta"), name="", labels=c(nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+  
  #  scale_shape_manual(values=c(nodist=16, dist=16, nodist_gapf=19, dist_gapf=19), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
  
  scale_size_continuous(range=c(1,8), limits=c(0,300), name="V of killed trees (m3/ha)")+
  ylab("")+
  xlab("")+
  ggtitle("Gapfilling: intensity\n(all devclasses)")+
  theme(legend.position="bottom", legend.direction="vertical")

map_intensity_gapfonly

# DISTURBANCE MAP: GAPFILLING, DEVCLASSES 4-8

map_intensity_gapfonly_devcl48 <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2) +
  geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
  # geom_sf(data=pssf2[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
  #  geom_sf(data=pssf2[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
  geom_sf(data=n9sf2[n9sf2$gapf_vkilled<=0 & n9sf2$maxdevclass>3,], aes( col="nodist_gapf"), shape=19, alpha=0.3)+
  geom_sf(data=n9sf2[n9sf2$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=19, alpha=0.3)+
  
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
  #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
  
  
  xlim(185000, 500000) +
  ylim(6600000, 7050000)+
  scale_colour_manual(values=c(nodist_gapf="green", dist_gapf="magenta"), name="", labels=c(nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+  
  #  scale_shape_manual(values=c(nodist=16, dist=16, nodist_gapf=19, dist_gapf=19), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
  
  scale_size_continuous(range=c(1,8), limits=c(0,300), name="V of killed trees (m3/ha)")+
  ylab("")+
  xlab("")+
  ggtitle("Gapfilling: intensity\n(devclass >=4)")+
  theme(legend.position="bottom", legend.direction="vertical")

map_intensity_gapfonly_devcl48

# DISTURBANCE MAP: POST-STORM INVENTORY

thresh <- 0
map_intensity <- ggplot()+
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2, ) +
  geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  geom_point(data=ps[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
  geom_point(data=ps[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
  
  
  xlim(185000, 500000) +
  ylim(6600000, 7050000)+
  scale_colour_manual(values=c(nodist="green", dist="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance"))+
  scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
  ylab("")+
  xlab("")+
  ggtitle("Post-storm inventory:\ndisturbance intensity")+
  theme(legend.position="bottom", legend.direction="vertical")

map_intensity
# 
# ggsave(map_intensity, file="plots/map_distintens_noaddplot_v0.1.pdf", height=7, width=4.2)


maps_distintens_gapfilling<- ggarrange(map_intensity, map_intensity_gapfonly_devcl48, map_intensity_gapfonly, ncol=3, nrow=1, common.legend = T, legend = "bottom")

ggsave(maps_distintens_gapfilling, file="plots/maps_distintens_gapfilling_v0.2.pdf", height=7, width=12)


##### LEGACY ETC ####

# HERE 20/4

# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# ps[, mean(V_killedstorm), by=maxdevclass]
# ps[V_killedstorm>0, median(V_killedstorm), by=maxdevclass]
# 
# 
# # checking
# ps_by_dclass
# gapf_by_dclass[order(maxdevclass)]
# # damage probabilities match well, deviations mainly in devlasses 7+8, where there are only few observations.
# # but damaged volumes deviate:
# ### lower numbers in general can be expected, as gapfilled plots are often on the border of the study area or in less-disturbed areas (gaps)
# ### but damaged vol in gapfilled plots is higher in.devclass 6 than 5, while it is the other way around in the pstorm data
# 
# # could this be because the mean of the gapfilled plots is based on the mean of the disturbed plots
# ps_by_dclass$mean_distvol2<- ps[V_killedstorm>0, mean(V_killedstorm), by=maxdevclass][,2]
# #gapf_by_dclass$mean_vkilled2 <- n9[gapf_vkilled>0, mean(gapf_vkilled, na.rm=T), by=maxdevclass]$V1
# n9[gapf_vkilled>0, mean(gapf_vkilled, na.rm=T), by=maxdevclass]
# 
# setkey(ps_by_dclass, maxdevclass)
# setkey(gapf_by_dclass, maxdevclass)
# 
# 
# gapf_by_dclass[ps_by_dclass]
# ps_gapf_devclass<- ps_by_dclass[gapf_by_dclass]
# 
# 
# ps_gapf_devclass[, .(maxdevclass, V1, n_tot, n_dist, mean_distvol, mean_distprob, i.n_tot, i.n_dist, mean_vkilled)]
# 
# 
# n9[, sum(gapf_vkilled, na.rm=T)]
# ps[layer==1, sum(V_killedstorm)]
# 
# gapf_by_dclass[order(maxdevclass)]
# 
# 
# ps[V_killedstorm>0, median(V_killedstorm), by=maxdevclass]
# 
# ps[]
# 
# 
# ps[maxdevclass==5 & layer==1, hist(V_killedstorm, breaks=40)]
# ps[maxdevclass==6 & layer==1, hist(V_killedstorm, breaks=40)]
# 
# ps[maxdevclass==5 & layer==1, mean(V_killedstorm)]
# ps[maxdevclass==5 & layer==1 & V_killedstorm>0, mean(V_killedstorm)]
# 
# ps[maxdevclass==6 & layer==1, mean(V_killedstorm)]
# ps[maxdevclass==6 & layer==1 & V_killedstorm>0, mean(V_killedstorm)]
# 
# ps[maxdevclass==5 & layer==1, median(V_killedstorm)]
# 
# gapf_by_dclass
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# #### END 18/4/23 ###
# # questionable if using the maxdevclass's ba improves stuff, or if there's still something weird going on
# 
# n9[, plot(maxdevclass.cohort_ba~focuscohort_ba)]
# 
# n9[, mean(focuscohort_ba), by=maxdevclass]
# n9[, mean(maxdevclass.cohort_ba, na.rm=T), by=maxdevclass]
# 
# 
# 
# ps[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
# ps[layerstat=="focus", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
# ps[layerstat=="secondary", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
# ps[cohort_damaffected==T, mean(BA_layer_tot), by=DevClass]# a bit awkward, >=0 is total number, difficult to get otherwise; note: this considers stand-level V_killedstorm in all three layers of the larger devclass cohort, but as it's a ratio, that's fine.
# 
# n9[, hist(gapf_v_per_ba_dam*kuvppa*gapf_distsampled, breaks=40, xlim=range(0:30))]
# n9[, hist(gapf_vkilled)]
# 
# ps[, hist(V_killedstorm, breaks=300, xlim=range(0:30))]
# 
# plot(n9[, gapf_v_per_ba_dam*kuvppa*gapf_distsampled]~n9[, gapf_vkilled])
# abline(0,1)
# 
# #### ATTENTION: THE FOLLOWING SHOULD (roughly) CORRESPOND!
# # check where that deviation comes from
# n9[, mean(gapf_v_per_ba_dam*kuvppa*gapf_distsampled, na.rm=T)]
# n9[, mean(gapf_vkilled, na.rm=T)]
# 
# 
# 
# # problem lies somewhere in maxdevclass_ba, that produces a lot of nas
# n9[, sum(is.na(maxdevclass.cohort_ba))]
# n9[, sum(is.na(kuvppa))]
# 
# ?hist
# 
# 
# 
# 
# 
# 
# ps[, mean(BA_layer_tot), by=maxdevclass
#    
#    n9[distclass=gapf_distprob
#       
#       
#       n9[gapf_vkilled==Inf, gapf_vkilled:=0]
#       
#       n9[is.na(gapf_distprob), gapf_distprob:=0]
#       n9[, mean(gapf_distprob, na.rm=T), by=devclass]
#       n9_damprob<- n9[, mean(gapf_distprob, na.rm=T), by=devclass]
#       
#       ps_damprob<- ps[layer==1, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=DevClass]# approximate, only layer 1, i.e. not considering damage-'inducing' secondary stands
#       
#       
#       
#       n9[, mean(gapf_distprob, na.rm=T), by=maxdevclass]
#       n9[maxdevclass==1, .(devclass, maxdevclass, kehluo, j2kehluo, seedshelter, gapf_distprob)]
#       
#       
#       
#       n9[, maxdevclass:=max(kehluo, j2kehluo, na.rm=T), by=kaid]
#       table(n9[, maxdevclass])
#       
#       
#       n9[, seedshelter:=ifelse(j2kehluo>kehluo, T, F)]
#       n9_damprob<- n9[, mean(gapf_distprob, na.rm=T), by=maxdevclass]
#       
#       n9_damprob
#       
#       n9[seedshelter==T, .(devclass, maxdevclass, kehluo, j2kehluo, seedshelter)]
#       
#       
#       n9[, mean(gapf_vkilled), ]
#       ps[layer==1, mean(V_killedstorm)]
#       
#       n9[, devclass:=DevClass]
#       
#       
#       vdam<- n9[order(devclass, domspec), mean(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
#       ps_vdambydclass<- ps[layer==1 , mean(V_killedstorm, na.rm=T), by=.(devclass, Species)]
#       ps_vdam<- ps_vdambydclass[order(devclass, Species)]
#       vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("devclass", "Species"))
#       setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"), skip_absent=TRUE)
#       
#       
#       
#       
#       
#       
#       head(n9)
#       
#       vdam<- n9[order(devclass, domspec), mean(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
#       ps_vdambydclass<- ps[layer==1 , mean(V_killedstorm, na.rm=T), by=.(devclass, Species)]
#       ps_vdam<- ps_vdambydclass[order(devclass, Species)]
#       vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("devclass", "Species"))
#       setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"), skip_absent=TRUE)
#       
#       
#       
#       
#       
#       
#       vdam
#       setnames(ps_vdam, c("devclass", "Species"), c("devclass", "domspec"), skip_absent=TRUE)
#       
#       vdam_all2<- rbind(vdam, ps_vdam)
#       
#       vdam_all2[, type:=c(rep("gapfilled", nrow(vdam)), rep("inventoried", nrow(ps_vdam)))]
#       
#       ggplot(data=vdam_all2, aes(fill=as.factor(domspec), y=V1, x=devclass, col=type))+
#         geom_bar(position="dodge", stat="identity")
#       
#       
#       
#       
#       # veeery little disturbance in gapfilled plots; still an NA/0 coding thing?
#       
#       ps[, sum(is.na(V_killedstorm))]
#       n9[, sum(is.na(gapf_vkilled))]
#       
#       
#       ps[, sum(V_killedstorm), by=devclass, ]
#       n9[, sum(gapf_vkilled)]
#       
#       
#       
#       vdam<- n9[order(devclass, domspec), sum(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
#       ps_vdambydclass<- ps[layer==1 , sum(V_killedstorm, na.rm=T), by=.(devclass, Species)]
#       ps_vdam<- ps_vdambydclass[order(devclass, Species)]
#       vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("devclass", "Species"))
#       setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"), skip_absent=TRUE)
#       
#       setnames(ps_vdam, c("DevClass", "Species"), c("devclass", "domspec"), skip_absent=TRUE)
#       
#       vdam_all2<- rbind(vdam, ps_vdam)
#       
#       vdam_all2[, type:=c(rep("gapfilled", nrow(vdam)), rep("inventoried", nrow(ps_vdam)))]
#       
#       
#       
#       ggplot(data=vdam_all2, aes(fill=as.factor(domspec), y=V1, x=devclass, col=type))+
#         geom_bar(position="dodge", stat="identity")
#       
#       setnames(ps, "DevClass", "devclass", skip_absent=TRUE)
#       ps[, vkilled:=V_killedstorm]
#       
#       
#       n9[, table(devclass)]
#       n9[, hist(devclass)]
#       
#       ps[layer==1, table(devclass)]
#       ps[layer==1, hist(devclass)]
#       
#       
#       ab<- ps[layer==1 & vkilled>0, mean(vkilled), by=devclass ]
#       setnames(ab, "V1", "inventory", skip_absent=TRUE)
#       xy <- n9[gapf_vkilled>0, mean(gapf_vkilled), by=devclass ]
#       setnames(xy, "V1", "gapfilling", skip_absent=TRUE)
#       
#       
#       # Damaged vol in disturbed plots
#       xy <- n9[gapf_vkilled>0, mean(gapf_vkilled), by=devclass ]
#       ab<- ps[layer==1 & vkilled>0, mean(vkilled), by=devclass ]
#       
#       vdam_ifdist2 <- rbind(ab, xy)
#       vdam_ifdist2$type <- c(rep("inventory", nrow(ab)), rep("gapfilling", nrow(xy)))
#       
#       ggplot(vdam_ifdist2, aes(x=devclass, fill=type, y=V1))+
#         geom_bar(position="dodge", stat="identity")+
#         ggtitle("Damaged vol in disturbed plots")+
#         ylab("damaged vol (m3/ha)")+
#         xlab("stand development classes")
#       
#       # share of disturbed plots
#       
#       ## gapfilled n9
#       gapfdam<- n9[gapf_vkilled>0, length(gapf_vkilled>0), by=devclass ]
#       gapfall <- n9[gapf_vkilled>=0, length(gapf_vkilled>=0), by=devclass ]
#       
#       setkey(gapfall, devclass)
#       setkey(gapfdam, devclass)
#       
#       gapfcomb <- gapfall[gapfdam, ]
#       
#       setnames(gapfcomb, c("V1", "i.V1"), c("nallplots", "ndistplots"))
#       gapfcomb[, distshare:=ndistplots/nallplots]
#       
#       ## pstorm
#       
#       pstormdam<- ps[layer==1 & vkilled>0, length(vkilled>0), by=devclass ]
#       pstormall <- ps[layer==1 & vkilled>=0, length(vkilled>=0), by=devclass ]
#       
#       setkey(pstormall, devclass)
#       setkey(pstormdam, devclass)
#       
#       pstormcomb <- pstormall[pstormdam, ]
#       
#       setnames(pstormcomb, c("V1", "i.V1"), c("nallplots", "ndistplots"))
#       pstormcomb[, distshare:=ndistplots/nallplots]
#       
#       pstormcomb[gapfcomb,]
#       
#       # PROBLEM: there are disturbances in gapfilling devclasses 1&3 even though there are none in the pstorm data
#       # this shouldn't be happening, if there is no matching devclass/spec combination in pstorm, dam probability for gapfilling should be 0.
#       #  search: #ghostdist
#       
#       distshares_both <- rbind(data.table(devclass=1:8, sharedamN_gapfilled=gapfcomb$distshare))
#       
#       
#       
#       
#       
#       ggplot(vdam_ifdist2, aes(x=devclass, fill=type, y=V1))+
#         geom_bar(position="dodge", stat="identity")+
#         ggtitle("Damaged vol in disturbed plots")+
#         ylab("damaged vol (m3/ha)")+
#         xlab("stand development classes")
#       
#       
#       
#       
#       
#       gapfdam[gapfall,]
#       
#       nrow(n9[gapf_vkilled>0, ], length(by=devclass)
#            
#            length(n9[gapf_vkilled>0, unique(kaid)])
#            
#            
#            xy <- n9[gapf_vkilled>0, length(gapf_vkilled>0), by=devclass ]
#            ab<- ps[layer==1 & vkilled>0, length(vkilled>0), by=devclass ]
#            
#            vdam_ifdist2 <- rbind(ab, xy)
#            vdam_ifdist2$type <- c(rep("inventory", nrow(ab)), rep("gapfilling", nrow(xy)))
#            
#            ggplot(vdam_ifdist2, aes(x=devclass, fill=type, y=V1))+
#              geom_bar(position="dodge", stat="identity")+
#              ggtitle("Damaged vol in disturbed plots")+
#              ylab("damaged vol (m3/ha)")+
#              xlab("stand development classes")
#            
#            
#            
#            
#            ps[layer==1 & vkilled>0, mean(vkilled), by=.(devclass, spec) ]
#            
#            n9[gapf_vkilled>0, mean(gapf_vkilled), by=.(devclass, domspec) ]
#            
#            
#            
#            ######h HERE 4/4/23 #####
#            
#            
#            
#            
#            
#            # discrepancies, could stem from NA/0 differences
#            
#            n9[, gapf_vkilled, by=.(domspec, devclass)]
#            ps[layer==1 , V_killedstorm, by=.(DevClass, Species)]
#            n9[is.na(gapf_vkilled), gapf_vkilled:=0]
#            
#            
#            vdam<- n9[order(devclass, domspec), mean(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
#            ps_vdambydclass<- ps[layer==1 , mean(V_killedstorm, na.rm=T), by=.(DevClass, Species)]
#            ps_vdam<- ps_vdambydclass[order(DevClass, Species)]
#            vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("DevClass", "Species"))
#            setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"))
#            vdam_all
#            
#            
#            
#            
#            vdam<- n9[order(devclass, domspec), sum(gapf_vkilled, na.rm=T), by=.(domspec, devclass)]
#            ps_vdambydclass<- ps[layer==1 , sum(V_killedstorm, na.rm=T), by=.(DevClass, Species)]
#            ps_vdam<- ps_vdambydclass[order(DevClass, Species)]
#            vdam_all<- merge(x=vdam, y=ps_vdam, by.x=c("devclass", "domspec"),by.y=c("DevClass", "Species"))
#            setnames(vdam_all, c("V1.x", "V1.y"), c("gapfilled", "pstorminv"))
#            
#            
#            
#            ##### HERE 31/3/23 ####
#            # gapfilling in principle works, check overall results
#            # note: different distribution of devclasses (quantify that!), so chweck by devclass (and spec)
#            
#            n9[is.na(gapf_vkilled), gapf_vkilled:=0]
#            
#            n9.gp.sf <- st_as_sf(n9)
#            
#            n9.gp.sf[n9.gp.sf$gapf_vkilled<=0,]
#            
#            n9
#            
#            
#            
#            thresh <- 0
#            map_intensity_gapf <- ggplot()+ 
#              coord_sf(crs = st_crs(3067)) +
#              
#              geom_sf(data=fi2, ) +
#              geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
#              geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
#              geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
#              geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled<=0,], aes( col="nodist_gapf"), shape=19, alpha=0.3)+
#              geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=19, alpha=0.3)+
#              
#              #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#              annotation_scale(location = "bl", width_hint = 0.5)+
#              # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
#              #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
#              #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
#              
#              
#              xlim(185000, 500000) +
#              ylim(6600000, 7050000)+
#              scale_colour_manual(values=c(nodist="green", dist="magenta", nodist_gapf="cyan", dist_gapf="orange"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
#              scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
#              ylab("")+
#              xlab("")+
#              ggtitle("Post-storm inventory: disturbance intensity")+
#              theme(legend.position="bottom", legend.direction="vertical")
#            
#            map_intensity_gapf
#            
#            ggsave(map_intensity_gapf, file="plots/map_distintens_gapf_v0.2.2.pdf", height=7, width=4.2)
#            
#            
#            thresh <- 0
#            map_intensity_gapf <- ggplot()+ 
#              coord_sf(crs = st_crs(3067)) +
#              
#              geom_sf(data=fi2, ) +
#              geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
#              geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
#              geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
#              geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled<=0,], aes( col="nodist_gapf"), shape=16, alpha=0.3)+
#              geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=16, alpha=0.3)+
#              
#              #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#              annotation_scale(location = "bl", width_hint = 0.5)+
#              # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
#              #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
#              #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
#              
#              
#              xlim(185000, 500000) +
#              ylim(6600000, 7050000)+
#              scale_colour_manual(values=c(nodist="green", dist="magenta", nodist_gapf="cyan", dist_gapf="orange"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
#              scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
#              ylab("")+
#              xlab("")+
#              ggtitle("Post-storm inventory: disturbance intensity")+
#              theme(legend.position="bottom", legend.direction="vertical")
#            
#            map_intensity_gapf2
#            
#            ggsave(map_intensity_gapf2, file="plots/map_distintens_gapf_v0.2.3.pdf", height=7, width=4.2)
#            
#            
#            
#            # checking distributions of disturbances within species/devlasses
#            
#            ps[DevClass==6 & V_killedstorm<100, hist(V_killedstorm, breaks=18)]
#            
#            
#            n9[devclass==6 & gapf_vkilled<100, hist( gapf_vkilled, breaks=18)]
#            
#            
#            dclassx=6
#            
#            vkilled_gapf<- n9[devclass==dclassx & gapf_vkilled<50, gapf_vkilled]
#            vkilled_ps <- ps[DevClass==dclassx & V_killedstorm<50 & layer==1, V_killedstorm]
#            vkilled_all<- data.table(vkilled=c(vkilled_gapf, vkilled_ps), source=c(rep("gapf", length(vkilled_gapf)), rep("ps", length(vkilled_ps))))
#            
#            ggplot(data=vkilled_all, aes(x=vkilled, fill=source))+
#              geom_density(position = "identity", alpha = 0.4)+
#              ggtitle(paste0("DevClass: ", dclassx))
#            
#            #### HERE 3/4/23 #####
#            # more undisturbed plots in n9, but that might be ok (plot selection...)
#            
#            n9[, mean(gapf_vkilled)]
#            
#            
#            
#            
#            
#            # map_intensity_gapf <- ggplot()+ 
#            #   coord_sf(crs = st_crs(3067)) +
#            #   
#            #   geom_sf(data=fi2, ) +
#            #   geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
#            #   geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
#            #   geom_sf(data=pssf[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
#            #   geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled<=0,], aes( col="nodist_gapf"), shape=17, alpha=0.3)+
#            #   geom_sf(data=n9.gp.sf[n9.gp.sf$gapf_vkilled>0,], aes( col="dist_gapf", size=gapf_vkilled), shape=17, alpha=0.3)+
#            #   
#            #   #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#            #   annotation_scale(location = "bl", width_hint = 0.5)+
#            #   # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
#            #   #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
#            #   #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
#            #   
#            #   
#            #   xlim(185000, 500000) +
#            #   ylim(6600000, 7050000)+
#            #   scale_colour_manual(values=c(nodist="green", dist="magenta", nodist_gapf="green", dist_gapf="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
#            #   scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
#            #   ylab("")+
#            #   xlab("")+
#            #   ggtitle("Post-storm inventory: disturbance intensity")+
#            #   theme(legend.position="bottom", legend.direction="vertical")
#            # 
#            # map_intensity_gapf
#            # 
#            # ggsave(map_intensity, file="plots/map_distintens_gapf_v0.2.1.pdf", height=7, width=4.2)
#            # 
#            # 
#            
#            # thresh <- 0
#            # map_intensity <- ggplot()+ 
#            #   coord_sf(crs = st_crs(3067)) +
#            #   
#            #   geom_sf(data=fi2, ) +
#            #   geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
#            #   #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#            #   annotation_scale(location = "bl", width_hint = 0.5)+
#            #   # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
#            #   geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
#            #   geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
#            #   
#            #   
#            #   xlim(185000, 500000) +
#            #   ylim(6600000, 7050000)+
#            #   scale_colour_manual(values=c(nodist="green", dist="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance"))+
#            #   scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
#            #   ylab("")+
#            #   xlab("")+
#            #   ggtitle("Post-storm inventory: disturbance intensity")+
#            #   theme(legend.position="bottom", legend.direction="vertical")
#            # 
#            # map_intensity
#            # 
#            # ggsave(map_intensity, file="plots/map_distintens_noaddplot_v0.1.pdf", height=7, width=4.2)
#            
#            
#            
#            
#            
#            
#            
#            
#            
#            ps[layer==1 , mean(V_killedstorm, na.rm=T), by=.(DevClass, Species)]
#            hist(ps[layer==1 & V_killedstorm>0,V_killedstorm], breaks=300)
#            hist(ps[layer==1 & V_killedstorm>0,V_killedstorm], breaks=300)
#            hist(n9[gapf_vkilled>0, gapf_vkilled], breaks=45)
#            
#            
#            hist(ps[layer==1 & V_killedstorm>0,V_killedstorm], breaks=300)
#            hist(n9[gapf_vkilled>0, gapf_vkilled], breaks=45)
#            
#            
#            
#            
#            table(n9$gapf_vkilled)
#            
#            
#            infkaids<- n9[gapf_vkilled==Inf, kaid]
#            n9[gapf_vkilled==Inf, gapf_viklled:=0]
#            
#            ########### HERE 30/3/22 ####
#            # the following seems to crash r:
#            ####n9[clusterid==clusteridx, ] <- n9_clustx2
#            plot(n9sf[n9sf$kaid%in%infkaids,1])
#            
#            
#            
#            ################
#            # in ps: used dominant species ba
#            
#            
#            
#            
#            
#            # from mikko's pre-processing:
#            #PPA = c(rep(kuvppa-ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3), 
#            #rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory
#            
#            n9domspec_ba:= kuvppa-ifelse(is.na(kuv_j2ppa), 0, j2ppa)
#            
#            n9_clustx2$kuvppa
#            n9_clustx2$j2ppa
#            
#            
#            
#            rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory
#       
#       
#       n9_clustx2[, gapf_distsampled:=sum(distprob+1)]
#       
#       
#       n9_clustx2$distprob
#       n9_clustx2$gapf_distsampled
#       
#       
#       distprob=0.5
#       sample(c(0:1), size=1, replace=T, prob=c(1-distprob, distprob))
#       
#       sample(0:100, 1, replace=T)
#       
#       probx=0.9
#       collect = 0
#       for(i in 1:100){
#         
#         tf<- sample(c(0:1), size=1, replace=T, prob=c(1-probx, probx))
#         collect=c(collect, tf)
#       }
#       sum(collect)
#       
#       
#       #creates a probability of 80% good watches an 20% effective watches.
#       sample (c('Good','Defective'), size=10, replace=T, prob=c(.80,.20))
#       
#       "Good"      "Good"      "Good"      "Defective" "Good"      "Good"     
#       "Good"      "Good"      "Defective" "Good"
#       
#       
#       sample(x, size, replace = FALSE, prob = NULL)
#       
#       
#       sample(x, size, replace = FALSE, prob = NULL)
#       
#       
#       
#       merge(d1, d2, by.x="a", by.y="b")
#       
#       
#       n9[kaid,]
#       
#       
#       
#       #check that layer1 has highest ba (leaving secondary cohort aside):
#       ps[, max(ba), by=id]
#       ps[layer==1, ba, by=id]
#       
#       
#       
#       
#       
#       x <- 3 
#       psx1[c((x*6+1):(x*6+6)), .(ba, BA_layer_rightbeforestorm, )]
#       psx1[, .(id, layer, ba, BA_orig, V_killedstorm, BA_layer_rightbeforestorm, BA_layer_tot, BA_standtot)][1:100, ]
#       
#       # Problem: is BA pre- or post-storm? 
#       ps[V_killedstorm>20,.(id, layer, ba, BA_orig, V_killedstorm, BA_layer_rightbeforestorm, BA_layer_tot, BA_standtot)][1:100, ]
#       
#       ps[BA_layer_rightbeforestorm>0, .(id, layer, ba, BA_orig, V_killedstorm, BA_layer_rightbeforestorm, BA_layer_tot, BA_standtot)][1:100]
#       # a bit unclear here. check with mikko. same for all layers
#       
#       ps[BA_layer_rightbeforestorm>0, hist(V_killedstorm)]
#       ps[BA_layer_rightbeforestorm>0, sum(V_killedstorm==0)/sum(V_killedstorm>=0)]
#       # 78% with ba_rightbeforestorm don't have disturbances...
#       
#       # additional issue: there seem to be duplicate stands (ids with 12 layers)
#       
#       table(ps[,length(ba), by=id]$V1)
#       table(ps[,length(ba), by=kaid]$V1)
#       ps[,length(ba), by=kaid]$V1
#       table(ps[,length(ba), by=kaid]$V1)
#       
#       ps[,length(ba), by=kaid]
#       
#       ps[kaid=="2_050_046_08",]
#       
#       
#       
#       #yes, indeed. looks to me like multiple stands within the plot.
#       # can't find any indicator for this in PS, so check corresponding nfi9 data
#       
#       nfi9aoi[nfi9aoi$kaid=="2_050_046_08",] #3 stands/kuvio 1:3, so mikko hasn't limited himself to kuvio==1
#       # but how to select which is kuvio 1 in ps?
#       
#       ps[kaid=="2_050_046_08",]
#       
#       # well, doesn't actually matter, as they are identical:
#       ps[kaid=="2_050_046_08" & layer==1,][1,]==ps[kaid=="2_050_046_08" & layer==1,][2,]
#       
#       # this needs to be reoslved earlier, see #remdupl
#       unique(ps[kaid=="2_050_046_08",]) # couldn't be simpler
#       
#       
#       
#       class(n9sf[n9inbuf[[1]],1])
#       
#       
#       st_crs(cc2)
#       
#       st_crs(cluster_centroids)
#       
#       
#       plot(cc2[cc2$clusterid=="42_48",])
#       plot(n9sf[n9sf$clusterid=="42_48",1], col="red")
#       
#       
#       
#       
#       
#       
#       n9sf[n9sf$clusterid=="42_48",1]
#       
#       xy <-  st_cast(cluster_centroids, "MULTIPOLYGON")
#       cluster_centroids
#       #cluster_centroids$clusterid <- 1:3
#       class(cluster_centroids)
#       plot(cluster_centroids)
#       
#       
#       
#       
#       
#       nrow(cluster_centroids)
#       
#       centrX
#       class(centrX)
#       
#       nrow(cluster_centroids)
#       cluster_centroids
#       cluster_centroids$clusterid <- n9_clusterids
#       
#       cluster_centroids2<- st_as_sf(cluster_centroids)
#       
#       plot(cluster_centroids2)
#       
#       
#       
#       
#       data.frame(centrX)
#       
#       c2 <- data.table(clusterid=cluster_centroids[,2], geom=cluster_centroids[,1])
#       c2
#       c3<- st_as_sf(c2)
#       
#       
#       rbind(st_as_sf(centrX), st_as_sf(centrX))
#       
#       plot(c3)
#       
#       cluster_centroids
#       data.frame(cluster_centroids)
#       class(cluster_centroids)
#       cluster_centroids <- st_as_sf(cluster_centroids)
#       
#       
#       nrow(cluster_centroids)
#       length(n9_clusterids)
#       class(cluster_centroids)
#       class(centrX)
#       plot(cluster_centroids)
#       
#       
#       
#       centrX <- st_centroid(n9sf[n9sf$clusterid==clidX, "clusterid"])
#       # distance to diagonally adjacebnt clusters sqrt(12^2+12^2) --> 18km buffer
#       
#       
#       
#       
#       
#       
#       
#       
#       
#       
#       
#       
#       
#       
#       
#       #### digression: checking & visualising disturbance intensity ####
#       
#       ps[layer==1, table(Storm_inv_severity)]
#       
#       ps[layer==1, hist(V_killedstorm, breaks=30, )]
#       ps[layer==1 & V_killedstorm>0, hist(V_killedstorm, breaks=30, )]
#       ps[layer==1 & V_killedstorm>0 & V_killedstorm<50 , hist(V_killedstorm, breaks=30, )]
#       
#       
#       vkilled_hist_all<- ggplot(ps[layer==1 & V_killedstorm>0], aes(x=V_killedstorm))+
#         geom_histogram(binwidth=5, fill="lightgrey", col="darkgrey")+
#         xlab("Volume of killed trees, m3/ha")+
#         ylab("N inventoried plots")+
#         ggtitle("V of killed trees (>=1m3/ha)")
#       vkilled_hist_all
#       
#       
#       vkilled_hist_max50 <- ggplot(ps[layer==1 & V_killedstorm>0 & V_killedstorm<=50], aes(x=V_killedstorm))+
#         geom_histogram(binwidth=1, fill="lightgrey", col="darkgrey")+
#         xlab("Volume of killed trees, m3/ha")+
#         ylab("N inventoried plots")+
#         ggtitle("V of killed trees (1 - 50m3/ha)")
#       vkilled_hist_max50
#       
#       vkilled_hists <- ggarrange(vkilled_hist_all, vkilled_hist_max50, ncol=1)
#       ggsave(vkilled_hists, file="plots/vkilled_hists.pdf", width=5, height=8)
#       
#       nrow(ps[layer==1 & V_killedstorm==0])
#       
#       1048/1717
#       
#       plot(ps$Storm_inv_severity~ps$V_killedstorm)
#       plot(ps$DevClass~ps$V_killedstorm)
#       
#       
#       ps[, mean(V_killedstorm), by=Storm_inv_severity]
#       ps[, median(V_killedstorm), by=Storm_inv_severity]
#       
#       # ok, so severity class 2 should provoke mgmt (spruce 10, pine 20m3 legal limit)
#       # class 1 might at least for spruce be (partialy) considered for mgmt
#       ps[Storm_inv_severity==1 & layer==1, hist(V_killedstorm)]
#       
#       ps[Storm_inv_severity==1 & layer==1, hist(V_killedstorm)]
#       ps[Storm_inv_severity==1 & layer==1 & spec==1, hist(V_killedstorm)]
#       ps[Storm_inv_severity==1 & layer==1 & spec==2, hist(V_killedstorm)] # spruce: <half over legal limit
#       # note: simplification, just looking at layer 1 species here...
#       
#       st_area(aoi_concave_bfd2)/1000000
#       
#       
#       
#       thresh <- 0
#       map_intensity <- ggplot()+ 
#         coord_sf(crs = st_crs(3067)) +
#         
#         geom_sf(data=fi2, ) +
#         geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
#         #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#         annotation_scale(location = "bl", width_hint = 0.5)+
#         # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
#         geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
#         geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
#         
#         
#         xlim(185000, 500000) +
#         ylim(6600000, 7050000)+
#         scale_colour_manual(values=c(nodist="green", dist="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance"))+
#         scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
#         ylab("")+
#         xlab("")+
#         ggtitle("Post-storm inventory: disturbance intensity")+
#         theme(legend.position="bottom", legend.direction="vertical")
#       
#       map_intensity
#       
#       ggsave(map_intensity, file="plots/map_distintens_noaddplot_v0.1.pdf", height=7, width=4.2)
#       
#       
#       
#       
#       map_overview <- ggplot()+ 
#         coord_sf(crs = st_crs(3067)) +
#         
#         geom_sf(data=fi2 ) +
#         geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="steelblue", alpha=0.6) +
#         #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#         annotation_scale(location = "bl", width_hint = 0.5)+
#         # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
#         
#         # xlim(185000, 500000) +
#         # ylim(6600000, 7050000)+
#         # scale_colour_manual(values=c(nodist="green", dist="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance"))+
#         # scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
#         ylab("")+
#         xlab("")
#       
#       map_overview
#       ggsave(map_overview, file="plots/map_overview.pdf", height=5, width=3)
#       
#       
#       
#       # adding gapfilling plots (not in us)
#       thresh <- 0
#       map_intensity_add <- ggplot()+ 
#         coord_sf(crs = st_crs(3067)) +
#         
#         geom_sf(data=fi2, ) +
#         geom_sf(data=aoi_concave_bfd2, col="steelblue", fill="white", size=1.2, alpha=0.8) +
#         #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
#         annotation_scale(location = "bl", width_hint = 0.5)+
#         geom_sf(data=n9ss_sf[n9ss_sf$maaluo==1,], aes(colour = "nodinv", show.legend = 3), , shape=3, size=1.2, alpha=0.3) + # only productive forest land...
#         
#         # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
#         geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
#         geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
#         xlim(185000, 500000) +
#         ylim(6600000, 7050000)+
#         scale_colour_manual(values=c(nodist="green", dist="magenta", nodmeas="grey"), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodmeas="not inventoried \n in post-dist inventory"))+
#         scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
#         ylab("lattitude")+
#         xlab("longitude")+
#         ggtitle("Post-storm inventory: disturbance intensity")
#       
#       map_intensity_add
#       
#       
#       #### CHECKING SELECTION OF CLUSTERS THAT SHOULD BE INCLUDED IN THE POST-STORM INVENTORY ####
#       # based on conditions
#       # min 3 plots with devclass 5-6
#       # if only 2 plots with devclass 5-6, there need to be 'several' (interpreted as >=2)
#       
#       # devclasses
#       # focus cohort
#       table(n9ss$kehluo, useNA = "ifany")
#       table(is.na(n9ss$kehluo)) #more than 50% NAs
#       # cohort 2
#       table(is.na(n9ss$j2kehluo)) # just 4% non-NA
#       table(n9ss$j2kehluo) 
#       
#       table(ps[layer==1, DevClass], useNA = "ifany") # none in PS
#       
#       n9ss[, clusterid:=paste(lohx, lohy, sep="_")]
#       n9ss[, n_devclass56:=sum(kehluo%in%c(5,6)), by=clusterid] 
#       n9ss[, n_devclass48:=sum(kehluo%in%c(4:8)), by=clusterid]
#       
#       n9ss[clusterid=="26_40"]
#       
#       
#       #n9ss[, .(mean(n_devclass56), in_ps), by=clusterid][, 2:3]
#       hist(n9ss[, mean(n_devclass56), by=clusterid]$V1)
#       table(n9ss[, mean(n_devclass56), by=clusterid]$V1)
#       
#       # ok, so most clusters in the non-inventoried plots have less than 3 devclasses 5-6 in subplots
#       # 17 clusters >= 3 
#       # note: this is only considering the 'main' cohort's dev class, i.e. seed trees might be excluded
#       # but these are few (see above, ~20 plots)
#       
#       # exclude those clusters with 3 devclass 5-6 plots? these should have been inventoried, and probably weren't due to accessibility
#       
#       
#       # check condition "2 plots with devclass 5-6, several 4-8"
#       # i.e. there should be at least 4 devclass 4-8 plots (2 of devclass 5/6 + at least 2 devclass 4-8)
#       hist(n9ss[n_devclass56==2, mean(n_devclass48), by=clusterid]$V1)
#       table(n9ss[n_devclass56==2, mean(n_devclass48), by=clusterid]$V1)
#       # just 13 clusters that should have been included due to this condition
#       
#       hist(n9ss[n_devclass56==2, mean(n_devclass48), by=clusterid]$V1)
#       
#       # now check non-focus cohort
#       
#       n9ss[, n_devclass56_allcohorts:=sum(kehluo%in%c(5,6), j2kehluo%in%c(5,6)), by=clusterid]
#       n9ss[, n_devclass48_allcohorts:=sum(kehluo%in%c(4:8), j2kehluo%in%c(4:8,6)), by=clusterid]
#       
#       table(n9ss[, mean(n_devclass56_allcohorts), by=clusterid]$V1)
#       
#       n9ss[, plot(n_devclass56, n_devclass56_allcohorts)]
#       
#       table(n9ss[n_devclass56_allcohorts==2, mean(n_devclass48_allcohorts), by=clusterid]$V1)
#       
#       n9ss[,length(unique(clusterid))]
#       
#       ps[, clusterid:=paste(kuv_lohx, kuv_lohy, sep="_")]
#       ps[, length(unique(clusterid))]
#       
#       
#       # not that many clusters in the first place!!
#       # ps: 237, potential ps
#       
#       clusterids_in_ps <- ps[, unique(clusterid)]
#       
#       n9ss[, cluster_in_ps:=ifelse(clusterid%in%clusterids_in_ps, T, F)]
#       
#       table(n9ss[cluster_in_ps==T, mean(n_devclass56_allcohorts), by=clusterid]$V1)
#       # 10 clusters that should have been included based on non-ps plots only (cluster's plot n of devclasses 5,6 >2)
#       # i.e. the cluster was ps-inventoried, and the remaining non-inventoried ones would still justify getting there
#       # i.e. they were probably dropped due to accessibility [or: CC in between? // CHECK IF AVAILABLE]
#       temp<- n9ss[cluster_in_ps==T, mean(n_devclass56_allcohorts)>2, by=clusterid]
#       temp2<- temp[V1==T, clusterid]
#       n9ss[clusterid%in%temp2, check_clselec:="cl.in.ps_min3.dclass56"]
#       
#       
#       table(n9ss[cluster_in_ps==F, mean(n_devclass56_allcohorts), by=clusterid]$V1)
#       # 7 clusters that were not checked at all even though the conditions would have been fulfilled
#       # i.e. probably outside of the inventoried area
#       # check visually? -- No, not at the borders
#       temp<- n9ss[cluster_in_ps==F, mean(n_devclass56_allcohorts)>2, by=clusterid]
#       temp2<- temp[V1==T, clusterid]
#       n9ss[clusterid%in%temp2, check_clselec:="cl.notin.ps_min3.dclass56"]
#       
#       
#       
#       table(n9ss[n_devclass56_allcohorts==2 & cluster_in_ps==T, mean(n_devclass48_allcohorts), by=clusterid]$V1)
#       # 4 clusters that should have been included based on non-ps plots only
#       temp<- n9ss[n_devclass56_allcohorts==2 & cluster_in_ps==T, mean(n_devclass48_allcohorts)>3, by=clusterid]
#       temp2<- temp[V1==T, clusterid]
#       n9ss[clusterid%in%temp2, check_clselec:="cl.in.ps_2dclass56.min4dclass48"]
#       
#       
#       
#       
#       table(n9ss[n_devclass56_allcohorts==2 & cluster_in_ps==F, mean(n_devclass48_allcohorts), by=clusterid]$V1)
#       # 9 clusters that were not checked at all even though the conditions would have been fulfilled
#       # i.e. probably outside of the inventoried area
#       # check visually?
#       temp<- n9ss[n_devclass56_allcohorts==2 & cluster_in_ps==F, mean(n_devclass48_allcohorts)>3, by=clusterid]
#       temp2<- temp[V1==T, clusterid]
#       n9ss[clusterid%in%temp2, check_clselec:="cl.notin.ps_2dclass56.min4dclass48"]
#       
#       table(n9ss[, check_clselec], useNA="ifany")
#       
#       # UPDATE: this includes non-productive forest plots in the lsuters in question (see)
#       
#       
#       table(n9ss[maaluo==1, check_clselec], useNA="ifany")
#       
#       
#       
#       
#       
#       
#       
#       #### DEVELOPMENT CLASS NAs ####
#       # 54% of plots have NAs for development class
#       # note: even temporarily unstocked stands should have a value (1)
#       table(n9ss[, is.na(kehluo)])
#       
#       table(n9ss[cluster_in_ps==T, kehluo], useNA = "ifany")
#       table(n9ss[cluster_in_ps==F, kehluo], useNA = "ifany")
#       
#       # no dbh, some have BA and species indicated
#       table(n9ss[is.na(kehluo), keskilpm])
#       table(n9ss[is.na(kehluo), kuvppa], useNA = "ifany")
#       table(n9ss[is.na(kehluo), paaplaji], useNA = "ifany")
#       
#       table(n9ss[is.na(kehluo), is.na(kuvppa)], useNA = "ifany")
#       table(n9ss[is.na(kehluo), is.na(paaplaji)], useNA = "ifany")
#       
#       # unproductive forests or other non-forest land types?
#       # Susanne: check maaluo
#       table(n9ss[is.na(kehluo), maaluo], useNA = "ifany")
#       n9ss$maaluo
#       maaluo_devclassNA<- data.table(table(n9ss[is.na(kehluo), maaluo], useNA = "ifany"))
#       maaluo_devclassNA[, landclass:=c("poorly productive forest", "unproductive forest", "other forest land", "agriculture", "built-up land", "infrastructure", "power lines", "inland water", "sea")]
#       names(maaluo_devclassNA) <- c("maaluo_code", "N_plots", "maaluo_desc")
#       setcolorder(maaluo_devclassNA, c(1,3,2))
#       
#       maaluo_devclassNA
#       # ok, that's it, NA in devclass == not a productive forest (1)
#       
#       
#       #### 
#       
#       n9ss[, table(check_clselec, useNA = "ifany"), ]
#       
#       n9ss_sf2 <- st_as_sf(n9ss)
#       st_write(n9ss_sf2, dsn="data/nfi9_preselect_checkselection.gpkg", driver="GPKG", delete_dsn=T)
#       
#       n9ss_sf3 <- st_as_sf(n9ss[maaluo==1,])
#       st_write(n9ss_sf3, dsn="data/nfi9_preselect_checkselection_prodfor.gpkg", driver="GPKG", delete_dsn=T)
#       
#       
#       #### PREPARE/CHECK PREBAS INPUT
#       
#       # subset for productive forests
#       n9ss2 <- n9ss[maaluo==1, ] 
#       nrow(n9ss2)
#       
#       #devclasses
#       
#       # 1 Temporarily unstocked areas 
#       # 2 Young seedling stands
#       # 3 Advanced seedling stands 
#       # 4 Young thinning stands 
#       # 5 Advanced thinning stands 
#       # 6 Mature stands
#       # 7 Shelter tree stands
#       # 8 Seed tree stands
#       
#       
#       n9ss2[, hist(kehluo)]
#       n9ss2[, hist(j2kehluo)]
#       
#       ps[, hist(DevClass)]
#       
#       
#       ### DBH ### 
#       
#       n9ss2[, hist(keskilpm)]
#       n9ss2[, sum(is.na(keskilpm))]/nrow(n9ss2)
#       # still 54% without DBH
#       
#       # check with devclass
#       n9ss2[,table(kehluo)] # 50% seedling stands
#       n9ss2[, mean(keskilpm), by=kehluo]
#       n9ss2[, sum(is.na(keskilpm)), by=kehluo]
#       n9ss2[, sum(!is.na(keskilpm)), by=kehluo]
#       # all but seedling stands do have DBH.
#       
#       ### BA ### 
#       n9ss2[, hist(kuvppa)]
#       n9ss2[, sum(is.na(kuvppa))]/nrow(n9ss2)
#       # all with BA
#       
#       n9ss2[, hist(j2ppa)] #secondary cohort BA
#       # substract from total kuvppa to arrive at focus cohort BA
#       
#       
#       
#       ### H ###
#       n9ss2[, hist(keskipit/10)]
#       n9ss2[, sum(is.na(keskipit))]/nrow(n9ss2)
#       n9ss2[, mean(keskipit), by=kehluo]
#       n9ss2[, sum(is.na(keskipit)), by=kehluo]
#       n9ss2[, sum(!is.na(keskipit)), by=kehluo]
#       
#       # H only available for seedling stands
#       
#       
#       
#       
#       ### SPECIES ###
#       
#       # species proportions
#       n9ss2[, hist(paaplajios/10)]
#       n9ss2[, hist(sivplaji1os/10)]
#       n9ss2[, hist(1-sivplaji1os/10-paaplajios/10)]
#       
#       n9ss2[, range(1-sivplaji1os/10-paaplajios/10, na.rm=T)]
#       
#       
#       n9ss2[kehluo%in%c(2,3), hist(paaplajios/10)]
#       
#       n9ss2[, sum(is.na(paaplajios))] # unstocked?
#       n9ss2[kehluo==1, sum(is.na(paaplajios))] #yes.
#       
#       
#       # species coding
#       
#       n9ss2[, table(paaplaji, useNA = "ifany")]
#       n9ss2[, table(sivplaji1, useNA = "ifany")]
#       n9ss2[, table(sivplaji2, useNA = "ifany")]
#       
#       
#       n9ss2[, spec1:=paaplaji]
#       n9ss2[, spec2:=sivplaji1]
#       n9ss2[, spec3:=sivplaji2]
#       
#       
#       ## Simplify species (adapted from Mikko's pre-processing)
#       n9ss2[spec1 %in% c(3:10, paste("B", 0:9, sep="")), spec1:=3]
#       n9ss2[spec1 %in% c("A1", "A2", "A3", "A8"), spec1:=1]
#       n9ss2[spec1 %in% c("A4", "A5", "A6", "A7", "A9", "A0"), spec1:=2]
#       
#       n9ss2[spec2 %in% c(3:10, paste("B", 0:9, sep="")), spec2:=3]
#       n9ss2[spec2 %in% c("A1", "A2", "A3", "A8"), spec2:=1]
#       n9ss2[spec2 %in% c("A4", "A5", "A6", "A7", "A9", "A0"), spec2:=2]
#       
#       n9ss2[spec3 %in% c(3:10, paste("B", 0:9, sep="")), spec3:=3]
#       n9ss2[spec3 %in% c("A1", "A2", "A3", "A8"), spec3:=1]
#       n9ss2[spec3 %in% c("A4", "A5", "A6", "A7", "A9", "A0"), spec3:=2]
#       
#       
#       n9ss2[, table(spec1)]
#       n9ss2[, table(spec2)]
#       n9ss2[, table(spec3)]
#       
#       ## secondary cohort species: 
#       # kuv_j2paaplaji, kuv_j2sivplaji1, kuv_j2sivplaji2),
#       
#       