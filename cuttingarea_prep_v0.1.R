# Getting area of management type to restrict prebas mgmt
# not available for sim period, starting in 2009.
# relate areas of mgmt types to total removals, then use this relationship to scale to removals


library(sf)
library(mapview)
aoi_concave_bfd2 <- st_read("data/aoi_concave_bfd2.gpkg")
fc <- st_read("adddata/fcentres_nosea.gpkg")
fc2 <- st_read("/scratch/project_2000994/jholder/resonate_cs1/prebastest/adddata/forestcentres_borders")
mapview(fc2, label=fc2$MKESKUS)+aoi_concave_bfd2
library(leaflet)
#for now: use forest centres 3+5 (Pirkanmaa & Häme-Uusimaa); these two are virtually entirely within aoi. other might distort stuff, maybe come back to this later. 
# it's just about ratios and relationships here, not absolute numbers, so maximum overlap might be more reliable...
# hod on, mktas needed!

fareas<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/adddata/harvest_stats/areafellings_09-_mktas.csv")
rems<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/adddata/harvest_stats/roundwrem_15-_mktas.csv")

mktas<- st_read("/scratch/project_2000994/jholder/resonate_cs1/prebastest/adddata/SuomenMaakuntajako_2021_10k_madevalid/SuomenMaakuntajako_2021_10k.shp")

                mapview(mktas, label=mktas$NAMEFIN)+aoi_concave_bfd2
# so Uusimaa, Kanta-Häme, Päijät-Häme, Pirkanmaa, Etelä-Pohjanmaa
                
setnames(fareas, c("1 Uusimaa", "5 Kanta-H\344me", "6 Pirkanmaa",  "7 P\344ij\344t-H\344me", "14 South Ostrobothnia"), c("uusimaa", "kanta_hame", "pirkanmaa", "paijat_hame", "etela_pohjanmaa"))
rems$Region <- as.factor(rems$Region)

rems[Region=="1 Uusimaa", Region:="uusimaa"]
rems[Region=="5 Kanta-H\344me", Region:="kanta_hame"]
rems[Region=="6 Pirkanmaa", Region:="pirkanmaa"]
rems[Region=="7 P\344ij\344t-H\344me", Region:="paijat_hame"]
rems[Region=="14 South Ostrobothnia", Region:="etela_pohjanmaa"]

rems2 <- rems[Region%in%c("uusimaa", "kanta_hame", "pirkanmaa", "paijat_hame", "etela_pohjanmaa"),]
setnames(rems2, "Grand total All species", "removals")

rems2[year<2021, mean(removals), by=Region]

fareas[, .(Year, `Method of harvesting`, uusimaa, kanta_hame, pirkanmaa, paijat_hame, etela_pohjanmaa)]
setnames(fareas, c("Year", "Method of harvesting"), c("year", "mgmt_type"))
      fareas2  <-  melt(fareas, id.vars = c('year', 'mgmt_type'), 
              measure.vars = c("uusimaa", "kanta_hame", "pirkanmaa", "paijat_hame", "etela_pohjanmaa"))
fareas2[, unique(mgmt_type)]

      fareas2[mgmt_type=="Area treated with fellings", mgmt_type:="total" ]
      fareas2[mgmt_type=="First thinning", mgmt_type:="thin_f" ]
      fareas2[mgmt_type=="Other thinning", mgmt_type:="thin_o" ]
      fareas2[mgmt_type=="Removal of seed trees and shelterwood trees", mgmt_type:="seedremoval" ]
      fareas2[mgmt_type=="Clearcutting", mgmt_type:="clearcut" ]
      fareas2[mgmt_type=="Seed tree and shelterwood felling", mgmt_type:="seedcut" ]
      fareas2[mgmt_type=="Other regeneration felling", mgmt_type:="regeneration" ]
      fareas2[mgmt_type=="Other fellings", mgmt_type:="other" ]
fareas2     

setnames(fareas2, c("variable", "value"), c("region", "vol"))
fareas2[, vol:=as.numeric(vol)]

ggplot(data=fareas2[region=="uusimaa"], aes(x=year, y=vol, col=mgmt_type))+
  geom_line()

ggplot(data=fareas2[region=="kanta_hame"], aes(x=year, y=vol, col=mgmt_type))+
  geom_line()

# ok, this needs some simplification for prebas input (less mgmt types/summarising)

fareas2[region=="uusimaa" & year==2016]
fareas2[region=="kanta_hame" & year==2016]

#source of mgmt areas from ibccarbonruns: 
#  https://github.com/ForModLabUHel/IBCcarbon_runs/blob/9b50b521840a424a5da10c0e3bf44400a4fe5ca7/finRuns/Rsrc/settings.r#L223
#  "/scratch/project_2000994/PREBASruns/metadata/maakunta/harvest.xlsx"
# cc area calculation:, e.g. uusimaa, 2016:
#   
# =Luke_Met_Hakkuut_01a!$AS405 +
#   Luke_Met_Hakkuut_01a!$AT405 + 
#   Luke_Met_Hakkuut_01a!$AU405 +
#   Luke_Met_Hakkuut_01a!$AV405+
#   Luke_Met_Hakkuut_01a!$AW405

# i.e. cc = clearcut + seed tree cutting + other regeneration + other fellings

# thinning, uusimaa 16
# =Luke_Met_Hakkuut_01a!AQ405+Luke_Met_Hakkuut_01a!AR405
# i.e. thinning = first thinning + other thinning  (probably not used; thinnings not indicated in area limit in prebas input, but the 'overshoot' area)



# first thinning: hardcoded in xls, no idea where the values come from, and sometimes not even close to what is in Luke_Met_Hakkuut_01a.
# ignore, use first thin directly, and leave other thins to be done by prebas withoput limit

fareas2[mgmt_type=="thin_f", mean(vol,na.rm=T), by=region]
fareas2[, unique(mgmt_type)]
fareas2[mgmt_type%in%c("clearcut", "seedcut", "regeneration", "other"), mean(vol, na.rm=T), by=region]


setkey(fareas2, region, year)
setnames(rems2, c("Region" ,"Year"), c("region", "year"))
setkey(rems2, region, year)
rems2$`Forest ownership category` <- NULL
rems2[, year:=as.numeric(year)]
rems2 <- rems2[year<2021,]
fareas2 <- fareas2[year>=2015, ]
rems2$fthin <- fareas2[mgmt_type=="thin_f", vol]
rems2$cc <- fareas2[mgmt_type%in%c("clearcut", "seedcut", "regeneration", "other"), sum(vol, na.rm=T), by=.(region, year)]$V1

rems2[, plot(fthin~removals)]
rems2[, plot(cc~removals)]

rems2[, mean(fthin)]
rems2[, mean(cc)]
rems2[, mean(removals)]

# target var: area of cc and fthin per m3 of harvested wood.
# units: million m3, ha
rems2[, fthin_rel:=fthin/removals]
rems2[, cc_rel:=cc/removals]

ggplot(rems2, aes(x=year, y=fthin_rel, col=region))+
  geom_line()

ggplot(rems2, aes(x=year, y=cc_rel, col=region))+
  geom_line()


# etelä-pohjanmaa shows clearly more mgmt area per m3 harvested.
# no area weighing here
# maybe get back to this later, but effect is probably small.



rems2[, mean(fthin_rel)]
rems2[, mean(cc_rel)]

#ha/million m3

load("data/prebasout/pout_dist0_pharv0_mgmt.reg.none1-3_fxba2_nodistrerun2_run1.Rdata")
cutareas_dummy<- pout$cutAreas
save(cutareas_dummy, file="data/cutareas_dummymatrix.Rdata")

load("data/harvlims_v0.1.Rdata")
harvlim_y1.98_plateau14
harvlim_y1.98_plateau14[98:100] <- harvlim_y1.98_plateau14[97]

#!cuttingArea columns are clcutA target(1) simuation(2);tending target(3), sim(4);firstThin targ(5) sim(6)


harvlim_y1.98_plateau14
cutareas_dummy[,1 ] <- rems2[, mean(cc_rel)]*harvlim_y1.98_plateau14
cutareas_dummy[,5 ] <- rems2[, mean(fthin_rel)]*harvlim_y1.98_plateau14


plot(cutareas_dummy[,2]~cutareas_dummy[,1])

length(cutareas_dummy[,1 ])
length(rems2[, mean(cc_rel)]*harvlim_y1.98_plateau14)

# whew, this will heavily reduce the amount of clearcuts.
cutareas_dummy[,c(2,4,6)] <- 0
cutareasX <- cutareas_dummy
save(cutareasX, file="data/cutareasX_v0.1.Rdata")











