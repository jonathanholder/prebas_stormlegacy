library(sf)
library(data.table)
library(mapview)
aoi<- st_read("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/aoi_concave_bfd2.gpkg")
load("/scratch/project_2000994/RCP/CanESM2.rcp26.rdata")
can26<- dat

coord<- read.csv("/scratch/project_2000994/RCP/coordinates")
cids <- st_as_sf(coord, coords=c("x","y"))
st_crs(cids) <- "EPSG:4326"
aoi2<- st_transform(aoi, st_crs(cids)) # harmoinse crs for st_within

mapview(cids)

aoi_within<- st_within(cids, aoi2, sparse = F)

cids_aoi<- cids[aoi_within,]

mapview(cids_aoi)

ids_within<- coord[aoi_within,]$ID

c26<- can26[id%in%ids_within, ]

# period required: 1991-2100
# 365 day years
# rday: day after 1980-01-01
fyear = 1991

par<- c26[rday>(fyear-1980)*365, mean(PAR), by=rday]$V1
tair<- c26[rday>(fyear-1980)*365, mean(TAir), by=rday]$V1
vpd<- c26[rday>(fyear-1980)*365, mean(VPD), by=rday]$V1
precip<- c26[rday>(fyear-1980)*365, mean(Precip), by=rday]$V1
co2<- c26[rday>(fyear-1980)*365, mean(CO2), by=rday]$V1

# -2100:
save(par, tair, vpd, precip, co2, file="data/weather_aoimeans_91-2100_r26_canesm.Rdata")

# -2090:
lyear = 2090
par<- par[1:((lyear-fyear+1)*365)]
tair<- tair[1:((lyear-fyear+1)*365)]
vpd<- vpd[1:((lyear-fyear+1)*365)]
precip<- precip[1:((lyear-fyear+1)*365)]
co2<- co2[1:((lyear-fyear+1)*365)]
save(par, tair, vpd, precip, co2, file="data/weather_aoimeans_91-2090_r26_canesm.Rdata")
