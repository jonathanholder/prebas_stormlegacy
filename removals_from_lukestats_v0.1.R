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

# these include sea areas, which would distort the removals per area
fi <- st_read("adddata/fi_border_nosea.gpkg")

#harmonise crs'
st_crs(fc)
st_crs(fi)

fi2<- st_transform(fi, st_crs(fc))
fc2<- st_intersection(fc, fi2)
fc2[,2:5] <- NULL


# read statictics
# roundwood removals 96-14 by forest centre and assortment
# source: https://statdb.luke.fi/PxWeb/pxweb/en/LUKE/LUKE__04%20Metsa__02%20Rakenne%20ja%20tuotanto__06%20Puun%20markkinahakkuut__06%20Arkisto/01c_Teollisuuspuun_hakkuut_v.px/table/tableViewLayout2/

rems <- fread("adddata/lukedb_rwoodrems_96-14_region.assort.csv")
rems
rems[Year==2000, ]

rems$Region <- as.factor(rems$Region)
rems[, levels(Region)]

mapview(list(aoix, fc2))
# remove sea areas by clipping?

aoi_nosea<- st_union(st_intersection(aoix, fc2))
mapview(aoi_nosea)
# easy. Should this be done for inland waters as well?


# subset for forest centress overlaping with aoi
mapview(list(aoix, fc2))
aoi_fcs <- c(2:8, 101, 102)# visually get forest centres that obverlap

rems[,fc_code:=substr(Region, 1, 2)] # forest centre code
rems[fc_code=="Wh", fc_code:=99] # simplify...
rems[fc_code=="1a", fc_code:=101]
rems[fc_code=="1b", fc_code:=102]
rems[, fc_code:=as.numeric(fc_code)]
rems2 <- rems[fc_code%in%aoi_fcs]


plot(rems2$`Energy wood`~rems2$Year)
as.numeric(rems2$`Grand total`)-as.numeric(rems2$`Logs total`)-as.numeric(rems2$`Pulpwood total`)


# no data for fc 102 in 2012, replace with previous year
rems2[Year==2012 & fc_code==102,][, 4:13]
rems2[Year==2012 & fc_code==102,][, 4:13] <- rems2[Year==2011 & fc_code==102,][, 4:13]


# 
# koke_fcs <- c("2 Lounais-Suomi", "3 Häme-Uusimaa", "5 Pirkanmaa", "7 Etelä- ja Keski-Pohjanmaa", "8 Keski-Suomi")
# rems2<- rems[Region%in%koke_fcs]
# 
# rems2[, fc_code:=substr(Region, 1, 2)]
# 


# subset forest centres
fc3 <- fc2[fc2$MKESKUS%in%aoi_fcs,]


# area of whole forest centre
fc3$area <- as.numeric(st_area(fc3)/1e6)

# area of forest centre within kokemäenjoki area
aoi_fcs<- st_intersection(fc3, aoi_nosea)
aoi_fcs$area_aoioverlap <- as.numeric(st_area(aoi_fcs)/1e6)

#dt
aoi_fcs_dt<- data.table(aoi_fcs)
aoi_fcs_dt$geometry <- NULL

# expand for all years
aoi_rems<- aoi_fcs_dt[rep(1:nrow(aoi_fcs_dt),19),]
aoi_rems[, year:=rep(1996:2014, each=9)]




# add total removals
aoi_rems$totrems <- as.numeric(unlist(rems2[, "Grand total"]))
aoi_rems$pulprems <- as.numeric(unlist(rems2[, "Pulpwood total"]))
aoi_rems$logrems <- as.numeric(unlist(rems2[, "Logs total"]))

# weigh by overlap
aoi_rems[, rems_within_aoi:=totrems*area_aoioverlap/area]
aoi_rems[, p.rems_within_aoi:=pulprems*area_aoioverlap/area]
aoi_rems[, l.rems_within_aoi:=logrems*area_aoioverlap/area]
# sum up
aoi_totrems<- aoi_rems[, sum(rems_within_aoi), by=year]
names(aoi_totrems) <- c("year", "rem_tot")

aoi_totrems$rem_pulp <- aoi_rems[, sum(p.rems_within_aoi), by=year][,2]
aoi_totrems$rem_logs <- aoi_rems[, sum(l.rems_within_aoi), by=year][,2]

aoi_totrems[, rems_ha:=rem_tot*1000/(as.numeric(st_area(aoi_nosea))/10000*prodforest.share.aoi[1])]
aoi_totrems
#~3-4 m3/ha/a, very reasonable.
p_statrems<- ggplot(data=aoi_totrems)+
  geom_line(aes(x=year, y=rem_tot/1000, col="total roundwood"))+
  geom_line(aes(x=year, y=rem_pulp/1000, col="pulpwood"))+
  geom_line(aes(x=year, y=rem_logs/1000, col="sawlogs"))+
  ylim(0, 17.5)+
ylab(bquote('removals (million'~m^3 ~a^-1~")"))+
  xlab("")+
  scale_color_discrete(name="")+
  theme(legend.position="bottom")+
  ggtitle("Annual roundwood removals in study area")+
scale_x_continuous(breaks=seq(1996,2014,2))
#?theme
p_statrems

ggsave(p_statrems, file="plots/csFI_p_statrems_96-14.pdf", width=8, height=4.5)







prodforest.share.aoi
0.7034*st_area(aoi_concave_bfd2)


st_area(aoi_concave_bfd2)
fwrite(aoi_totrems, "data/aoi_statrems_96-14.csv")


# harvest limit
# yos
harv_01<- aoi_totrems[year>2000, rem_tot]
harv_98<- aoi_totrems[year>1997, rem_tot]


harvlim_y1.98_noharvprior01_plateau14 <- c(0,0,0,harv_01, rep(tail(harv_01, 1), 100-3-length(harv_01)))
harvlim_y1.98_plateau14 <- c(harv_98, rep(tail(harv_98, 1), 100-length(harv_98)))

length(harvlim_y1.98_noharvprior01_plateau14)
length(harvlim_y1.98_plateau14)

save(harvlim_y1.98_noharvprior01_plateau14, harvlim_y1.98_plateau14, file="data/harvlims_v0.1.Rdata")






harvlim_y1.98_noharvprior01_plateau14 <- c(0,0,0,harv_01, rep(tail(harv_01, 1), 100-3-length(harv_01)))
harvlim_y1.98_noharvprior01_plateau14 <- c(0,0,0,harv_01, rep(tail(harv_01, 1), 100-3-length(harv_01)))
aoi_totrems[year>2001, rem_tot]









plot_representedarea<- as.numeric(st_area(aoi_nosea))/10000*prodforest.share.aoi[1]/nsites


areasx <- unname(rep(plot_representedarea, nsites))



areasx
save(areasx, file="data/plotareas_v0.1.rData")

?regionPrebas
?InitMultiSite

# HERE 27/6/23
# next steps: 
# get harvlims from this, start with 1998, repeat last year until yos 100



# additional set without harvests before 2001
# get area per plot from aoi area and 0.7.. and into the format regionprebas requires






