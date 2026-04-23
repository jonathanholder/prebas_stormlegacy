# UPDATE: NEW FOREST CENTRE DATASET!
# previously: 96-2014 based on COMMERCIAL roundwood removals;
# new dataset: TOTAL roundwood removals (91-2014)
# substantial difference btw oiginal 96-14 total rems and 15- mkta-based total rems (+15%)

# based on removals_from_lukestats_v0.1.R
# adapting that for maakunta-based harvest statistics (2015-22)
source("r/nfi9_gapfilling.pstorm_v1.2_loop.preproc.R")
nrow(nfi9aoi)
library(mapview)
mapview(nfi9aoi)

# AIM: get forest area the plots in use represent (for harvest distribution)
# - looks like there's some value for the plot centres (see tomppo 2001 p71), $eduala?
# - what does this refer to? area the cluster represents?
#   - what about temporary plots/clusters?
#   - other land classes than productive forests?
#    - per cluster calculate the share of productive forest land (or land classes)
#.   - then based on that get the study area productive forest land (total area * mean share of productive forest per cluster)
#.   - that could be based on the permanent plots alone, should be representative
#.   - and I don't need anything plot-specific

# nfi9aoi # all plots
# nfi9aoi_12kmgrid # permanent plots only

names(nfi9aoi)


table(nfi9aoi$eduala)
table(nfi9aoi$maaluo)

# ok, maaluo==1 (prod forest) & kuvio==1 yield the 2616 plots I'm working with:
table(nfi9aoi_12kmgrid$maaluo, nfi9aoi_12kmgrid$kuvio)
# so use only kuvio==1, gets a bit complicated otherwise

nx<- data.table(nfi9aoi_12kmgrid)
nx <- nx[kuvio==1,]

table(nx$maaluo)/nrow(nx)
nsites<- nrow(nx[kuvio==1 & maaluo==1,])

prodforest.share.aoi <- table(nx$maaluo)/nrow(nx)[1]
save(prodforest.share.aoi, file="data/prodforest.share.aoi.Rdata")


table(nx$lohmuo)
table(nx[lohmuo==1, maaluo])/nrow(nx[lohmuo==1,])# 75%
table(nx[lohmuo==2, maaluo])/nrow(nx[lohmuo==2,])# vs 68% prod forest in sampling regions
# hm. necessary to split this?
# ignore for now




##### copied from removals_kokem_from_stats


library(sf)
library(data.table)
# 
# # read kokemäenjoki polygon
# koke <- st_read("adddata/kokemaenjoki_border.gpkg")
# st_area(koke)/1000000
# koke[2:6] <- NULL
# 
# # ~27000 km2
# 

### replace by aoi

aoix<- aoi_concave_bfd2


# read maakunta shp
mktas <- st_read("adddata/SuomenMaakuntajako_2021_10k_madevalid/SuomenMaakuntajako_2021_10k.shp")
## NOTE: untoil 2014 at forest centre level, not mkta (keep, in future also post-2014 rems interesting)
fc <- st_read("adddata/forestcentres_borders/mkeskus13tm35.shp")

#make geometries valif
fc <- st_make_valid((fc))
mktas <- st_make_valid((mktas))




# these include sea areas, which would distort the removals per area
fi <- st_read("adddata/fi_border_nosea.gpkg")

#harmonise crs'
st_crs(fc)
st_crs(mktas)
st_crs(fi)

fi2<- st_transform(fi, st_crs(fc))
fc2<- st_intersection(fc, fi2)
mktas2<- st_intersection(mktas, fi2)

fc2[,2:5] <- NULL
mktas2[,5:8] <- NULL


# read statictics
# roundwood removals 96-14 by forest centre and assortment
# source: https://statdb.luke.fi/PxWeb/pxweb/en/LUKE/LUKE__04%20Metsa__02%20Rakenne%20ja%20tuotanto__06%20Puun%20markkinahakkuut__06%20Arkisto/01c_Teollisuuspuun_hakkuut_v.px/table/tableViewLayout2/

# rems <- fread("adddata/lukedb_rwoodrems_96-14_region.assort.csv") # UPDATE!!!!!
rems <- fread("adddata/lukedb_rwoodrems_91-14_mkesk.assort.csv")
rems.m <- fread("adddata/lukedb_rwoodrems_15-22_mkta.assort.csv")


dim(rems)
dim(rems.m)

rems$Region <- as.factor(rems$`The Finnish Forest Centre, Regional Unit`)
rems.m$Region <- as.factor(rems.m$Region)
rems[, levels(Region)]
rems.m[, levels(Region)]

mapview(list(aoix, fc2))
mapview(list(aoix, mktas2))


# remove sea areas by clipping?

aoi_nosea<- st_union(st_intersection(aoix, fc2))
mapview(aoi_nosea)
# easy. Should this be done for inland waters as well?


# subset for forest centress overlaping with aoi
mapview(list(aoix, fc2))
aoi_fcs <- c(2:8, 101, 102)# visually get forest centres that obverlap
mapview(list(aoix, mktas2))


mapview(list(aoix, mktas), zcol=c("x", "NATCODE"), )

#aoi_mktas <- c(1,4,6,9,10,11,12,13, 14,15)# visually get mktas that obverlap // wrong ids
aoi_mktas <- c(1,2,4,5,6,7,8,10,13, 14,15)# visually get mktas that obverlap


rems[,fc_code:=substr(Region, 1, 2)] # forest centre code
rems[fc_code=="WH", fc_code:=99] # simplify...
rems[fc_code=="1a", fc_code:=101]
rems[fc_code=="1b", fc_code:=102]
rems[, fc_code:=as.numeric(fc_code)]
rems[, unique(fc_code)]
rems[, unique(Region)]
rems2 <- rems[fc_code%in%aoi_fcs]


rems.m[,mkta_code:=substr(Region, 1, 2)] # forest centre code
rems.m[mkta_code=="WH", mkta_code:=99] # simplify... 99 = whole country
# rems.m[mkta_code=="1a", mkta_code:=101]
# rems.m[mkta_code=="1b", mkta_code:=102]
rems.m[, unique(mkta_code)]
rems.m[, unique(Region)]
rems.m[, mkta_code:=as.numeric(mkta_code)]
rems.m[, unique(mkta_code)]

rems.m2 <- rems.m[mkta_code%in%aoi_mktas]

rems.m2[, unique(mkta_code)]



#plot(rems2$`Energy wood`~rems2$Year)
plot(rems.m2$`Energywood All species`~rems.m2$Year)

#as.numeric(rems2$`Grand total`)-as.numeric(rems2$`Logs total`)-as.numeric(rems2$`Pulpwood total`)
as.numeric(rems.m2$`Grand total All species`)-as.numeric(rems.m2$`Logs All species`)-as.numeric(rems.m2$`Pulpwood All species`)# mktas: sudden intro of energywood from roundwood



# no data for fc 102 in 2012, replace with previous year
#rems2[Year==2012 & fc_code==102,][, 4:13]
#rems2[Year==2012 & fc_code==102,][, 4:13] <- rems2[Year==2011 & fc_code==102,][, 4:13]


# 
# koke_fcs <- c("2 Lounais-Suomi", "3 Häme-Uusimaa", "5 Pirkanmaa", "7 Etelä- ja Keski-Pohjanmaa", "8 Keski-Suomi")
# rems2<- rems[Region%in%koke_fcs]
# 
# rems2[, fc_code:=substr(Region, 1, 2)]
# 


# subset forest centres
fc3 <- fc2[fc2$MKESKUS%in%aoi_fcs,]

mktas2
#mktas2 <- st_cast(mktas2, "MULTIPOLYGON")

mktas2$NATCODE <- as.numeric(mktas2$NATCODE)
mktas3 <- mktas2[mktas2$NATCODE%in%aoi_mktas,]

mapview(mktas2)
mapview(mktas3)
# area of whole forest centre
fc3$area <- as.numeric(st_area(fc3)/1e6)
mktas3$area <- as.numeric(st_area(mktas3)/1e6)

# area of forest centre within kokemäenjoki area
aoi_fcs<- st_intersection(fc3, aoi_nosea)
aoi_fcs$area_aoioverlap <- as.numeric(st_area(aoi_fcs)/1e6)
aoi_mktas<- st_intersection(mktas3, aoi_nosea)
aoi_mktas$area_aoioverlap <- as.numeric(st_area(aoi_mktas)/1e6)




#dt
aoi_fcs_dt<- data.table(aoi_fcs)
aoi_fcs_dt$geometry <- NULL
aoi_mktas_dt<- data.table(aoi_mktas)
aoi_mktas_dt$geometry <- NULL

# expand for all years
aoi_rems<- aoi_fcs_dt[rep(1:nrow(aoi_fcs_dt),24),]
aoi_rems[, year:=rep(1991:2014, each=9)]

aoi_rems.m<- aoi_mktas_dt[rep(1:nrow(aoi_mktas_dt),8),]
aoi_rems.m[, year:=rep(2015:2022, each=11)]


# add total removals
aoi_rems$totrems <- as.numeric(unlist(rems2[`Roundwood assortment`=="Grand total", "All species"]))
aoi_rems$pulprems <- as.numeric(unlist(rems2[`Roundwood assortment`=="Pulpwood", "All species"]))
aoi_rems$logrems <- as.numeric(unlist(rems2[`Roundwood assortment`=="Logs", "All species"]))
#aoi_rems$pulprems <- as.numeric(unlist(rems2[, "Pulpwood total"]))))
#aoi_rems$logrems <- as.numeric(unlist(rems2[, "Logs total"]))

# add total removals
aoi_rems.m$totrems <- as.numeric(unlist(rems.m2[, "Grand total All species"]))
aoi_rems.m$pulprems <- as.numeric(unlist(rems.m2[, "Pulpwood All species"]))
aoi_rems.m$logrems <- as.numeric(unlist(rems.m2[, "Logs All species"]))




#### heeerreee ###



# weigh by overlap
aoi_rems[, rems_within_aoi:=totrems*area_aoioverlap/area]
aoi_rems[, p.rems_within_aoi:=pulprems*area_aoioverlap/area]
aoi_rems[, l.rems_within_aoi:=logrems*area_aoioverlap/area]
# weigh by overlap
aoi_rems.m[, rems_within_aoi:=totrems*area_aoioverlap/area]
aoi_rems.m[, p.rems_within_aoi:=pulprems*area_aoioverlap/area]
aoi_rems.m[, l.rems_within_aoi:=logrems*area_aoioverlap/area]
# sum up
aoi_totrems<- aoi_rems[, sum(rems_within_aoi), by=year]
names(aoi_totrems) <- c("year", "rem_tot")
# sum up
aoi_totrems.m<- aoi_rems.m[, sum(rems_within_aoi), by=year]
names(aoi_totrems.m) <- c("year", "rem_tot")


aoi_totrems$rem_pulp <- aoi_rems[, sum(p.rems_within_aoi), by=year][,2]
aoi_totrems$rem_logs <- aoi_rems[, sum(l.rems_within_aoi), by=year][,2]

aoi_totrems.m$rem_pulp <- aoi_rems.m[, sum(p.rems_within_aoi), by=year][,2]
aoi_totrems.m$rem_logs <- aoi_rems.m[, sum(l.rems_within_aoi), by=year][,2]


aoi_totrems[, rems_ha:=rem_tot*1000/(as.numeric(st_area(aoi_nosea))/10000*prodforest.share.aoi[1])]
aoi_totrems
#~3-4 m3/ha/a, very reasonable.


aoi_totrems.m[, rems_ha:=rem_tot*1000/(as.numeric(st_area(aoi_nosea))/10000*prodforest.share.aoi[1])]
aoi_totrems.m
# 5m3/ha, still reasonable, but a clear increase...

rems[fc_code==99 & `Roundwood assortment`=="Grand total", `All species`]

p_statrems<- ggplot(data=aoi_totrems)+
  geom_line(aes(x=year, y=rem_tot/1000, col="total roundwood"))+
  geom_line(aes(x=year, y=rem_pulp/1000, col="pulpwood"))+
  geom_line(aes(x=year, y=rem_logs/1000, col="sawlogs"))+
  ylim(0, 25)+
  ylab(bquote('removals (million'~m^3 ~a^-1~")"))+
  xlab("")+
  scale_color_discrete(name="")+
  theme(legend.position="bottom")+
  ggtitle("Annual roundwood removals in study area")+
  scale_x_continuous(breaks=seq(1991,2014,2))
#?theme
p_statrems

# mapview(list(fc3, mktas3, aoi_nosea))
# 
# plot(rems[rems$fc_code==99,]$`Grand total`~c(1996:2014))
 rems[rems$fc_code==99,]$`Grand total`
plot(rems[fc_code==99 & `Roundwood assortment`=="Grand total", `All species`]~c(1991:2014))
rems[fc_code==99 & `Roundwood assortment`=="Grand total", `All species`]
natrems_mkta<- rems.m[mkta_code==99, `Grand total All species`]
plot(rems.m[rems.m$mkta_code==99,]$`Grand total All species`~c(2015:2022))
# 


natrems_fc<- rems[fc_code==99 & `Roundwood assortment`=="Grand total", `All species`]
natrems_mkta<- rems.m[mkta_code==99, `Grand total All species`]

aoirems_fc<- aoi_totrems$rem_tot
aoirems_mkta<- aoi_totrems.m$rem_tot


remcheck<- data.table(year=1991:2022, aoirems=c(aoirems_fc,aoirems_mkta), natrems=c(natrems_fc, natrems_mkta))

remplot<- ggplot(data=remcheck)+
  geom_line(aes(x=year, y=aoirems, col="aoirems"))+
  geom_line(aes(x=year, y=natrems, col="natrems"))+
  ylim(0,80000)+
  geom_vline(xintercept=2014)

remplot

ggsave(remplot, file="plots/harvlim_nat.aoi_91-2022.pdf", width=16*0.7, height=9*0.7)

remcheck$aoirems

harvlim_91.22<- remcheck$aoirems/1000

harvlim_1991.2090 <- c(harvlim_91.22, rep(tail(harvlim_91.22, 1), 100-length(harvlim_91.22)))*1000
harvlim_1991.2100 <- c(harvlim_91.22, rep(tail(harvlim_91.22, 1), 110-length(harvlim_91.22)))*1000

save(harvlim_1991.2090, harvlim_1991.2100, file="data/harvlims_v2_91.2090.2100.Rdata")
# 
# length(harvlim_1991.2090)
#  
# 
# 2+2
# 
# 
# harvlims_v0.2
# 
# 
# 
# 
# #### HERE 14/9/23 ######
# # national levels seem to line up nicely.
# # disaggregated ones don't, steep step btw 2014 and 15
# # rerun after clearing env, maybe some old stuff is still in the pipe
# 
# 
# 
# p_statrems_mkta<- ggplot(data=aoi_totrems.m)+
#   geom_line(aes(x=year, y=rem_tot/1000, col="total roundwood"))+
#   geom_line(aes(x=year, y=rem_pulp/1000, col="pulpwood"))+
#   geom_line(aes(x=year, y=rem_logs/1000, col="sawlogs"))+
#   ylim(0, 25)+
#   ylab(bquote('removals (million'~m^3 ~a^-1~")"))+
#   xlab("")+
#   scale_color_discrete(name="")+
#   theme(legend.position="bottom")+
#   ggtitle("Annual roundwood removals in study area")+
#   scale_x_continuous(breaks=seq(2015,2022,2))
# #?theme
# p_statrems_mkta
# 
# 
# centoaoi_concave_bfd2
# ggsave(p_statrems, file="plots/csFI_p_statrems_96-14.pdf", width=8, height=4.5)
# 
# 
# 
# 
# 
# 
# 
# prodforest.share.aoi
# 0.7034*st_area(aoi_concave_bfd2)
# 
# 
# st_area(aoi_concave_bfd2)
# fwrite(aoi_totrems, "data/aoi_statrems_96-14.csv")
# 
# 
# # harvest limit
# # yos
# harv_01<- aoi_totrems[year>2000, rem_tot]
# harv_98<- aoi_totrems[year>1997, rem_tot]
# 
# 
# harvlim_y1.98_noharvprior01_plateau14 <- c(0,0,0,harv_01, rep(tail(harv_01, 1), 100-3-length(harv_01)))
# harvlim_y1.98_plateau14 <- c(harv_98, rep(tail(harv_98, 1), 100-length(harv_98)))
# 
# length(harvlim_y1.98_noharvprior01_plateau14)
# length(harvlim_y1.98_plateau14)
# 
# save(harvlim_y1.98_noharvprior01_plateau14, harvlim_y1.98_plateau14, file="data/harvlims_v0.1.Rdata")
# 
# 
# load("data/harvlims_v0.1.Rdata")
# 
# harvlim_y1.98_noharvprior01_plateau14
# 
# harvlim_y1.98_noharvprior01_plateau14 <- c(0,0,0,harv_01, rep(tail(harv_01, 1), 100-3-length(harv_01)))
# harvlim_y1.98_noharvprior01_plateau14 <- c(0,0,0,harv_01, rep(tail(harv_01, 1), 100-3-length(harv_01)))
# aoi_totrems[year>2001, rem_tot]
# 
# 
# 
# 
# 
# 
# 
# 
# 
# plot_representedarea<- as.numeric(st_area(aoi_nosea))/10000*prodforest.share.aoi[1]/nsites
# 
# 
# areasx <- unname(rep(plot_representedarea, nsites))
# 
# 
# 
# areasx
# save(areasx, file="data/plotareas_v0.1.rData")
# 
# ?regionPrebas
# ?InitMultiSite
# 
# # HERE 27/6/23
# # next steps: 
# # get harvlims from this, start with 1998, repeat last year until yos 100
# 
# 
# 
# # additional set without harvests before 2001
# # get area per plot from aoi area and 0.7.. and into the format regionprebas requires
# 
# 
# 
# 
# 
# 
