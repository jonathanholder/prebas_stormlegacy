# estimate removals within kokemäenjoki AOI, 1996-2014
# average removals per area within forest centres (predecessor of maakuntas) * area within AOI

library(sf)
library(data.table)

# read kokemäenjoki polygon
koke <- st_read("adddata/kokemaenjoki_border.gpkg")
st_area(koke)/1000000
koke[2:6] <- NULL

# ~27000 km2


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

# subset for forest centress overlaping with kokemäenjoki area
koke_fcs <- c("2 Lounais-Suomi", "3 Häme-Uusimaa", "5 Pirkanmaa", "7 Etelä- ja Keski-Pohjanmaa", "8 Keski-Suomi")
rems2<- rems[Region%in%koke_fcs]

rems2[, fc_code:=substr(Region, 1, 2)]

# subset forest centres
fc3 <- fc2[fc2$MKESKUS%in%c(2,3,5,7,8),]


# area of whole forest centre
fc3$area <- as.numeric(st_area(fc3)/1e6)

# area of forest centre within kokemäenjoki area
koke_fcs<- st_intersection(fc3, koke)
koke_fcs$area_kokeoverlap <- as.numeric(st_area(koke_fcs)/1e6)

#dt
koke_fcs_dt<- data.table(koke_fcs)
koke_fcs_dt[,c(3,4)] <- NULL

# expand for all years
koke_rems<- koke_fcs_dt[rep(1:nrow(koke_fcs_dt),19),]
koke_rems[, year:=rep(1996:2014, each=5)]

# add total removals
koke_rems$totrems <- as.numeric(unlist(rems2[, "Grand total"]))

# weigh by overlap
koke_rems[, rems_within_koke:=totrems*area_kokeoverlap/area]
# sum up
koke_totrems<- koke_rems[, sum(rems_within_koke), by=year]


names(koke_totrems) <- c("year", "roundw_rems")
fwrite(koke_totrems, "data/kokemaenjoki_statrems_96-14.csv")

