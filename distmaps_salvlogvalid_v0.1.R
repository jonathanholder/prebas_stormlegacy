# checking cornelius senf disturbance maps
# aim: extract diturbance/mgmt reaction for NFI plots
# to validate mgmt reaction / prioritisation of intensively (>10m3/ha) plots
# note: nly for post-storm inv dataset, not gapfilled plots, as the disturbances are, well, gapfilled there...

library(sf)
library(mapview)
library(terra)
library(raster)
library(stars)
library(data.table)


# attention: all finnish case study labelled rasters in teams are for a smaller AOI (kokemäenjoki catchment area?)
# csmap<- st_read("adddata/distmaps/casestudy_south_western_finland.gpkg")
#  dmap<- raster("adddata/distmaps/disturbance_south_western_finland.tif")
# # amap<- rast("adddata/distmaps/agent_south_western_finland.tif")
#  
#  mapview(dmap) + 
#    mapview(aoi, col.regions="green", alpha.regions=0.3)
#  
 
#--> directly form zenodo

#Word of caution from Cornelius in metadata: 
#Remote sensing-based maps, while fascinating to look at, contain errors. If you intent to use the map for your research, please carefully read the #discussion on limitations in the paper accompanying the dataset. There will be many instances where the attribution (or even disturbance detection) is wrong. The maps are intended to give a broad, continental-scale overview on the distribution of disturbance agents.



#### READING DATA ####

## Senf Disturbance maps
sev <- read_stars("adddata/distmaps/disturbance_severity_1986-2020_finland.tif") # severity (0-1)
year <- read_stars("adddata/distmaps/disturbance_year_1986-2020_finland.tif") # year of disturbance (NA = nothing in 1986-2020 period)
agent <- read_stars("adddata/distmaps/fire_wind_barkbeetle_finland.tif") # agent:
# 1 = bark beetle or wind disturbances (both classes had to be grouped due to technical reasons)
# 2 = fire disturbances
# 3 = other disturbances, mostly harvest but might include salvage logging go small-scale natural disturbances and infrequent other natural agents (e.g., defoliation, avalanches, etc.)


# background plot info
av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")

# aoi based on post-storm inventory
aoi <- st_read("data/aoi_concave_bfd2.gpkg")



#### Processing ####

# crs etc
gf<- st_as_sf(av_gf[layer==1,], coords=c("longitude", "latitude"), crs=3067)
ps<- st_as_sf(av_ps[layer==1,], coords=c("x_nfi9", "y_nfi9"), crs=2393)


st_crs(year) <- "EPSG:3035" 
st_crs(sev) <- "EPSG:3035" 
st_crs(agent) <- "EPSG:3035" 


ps<- st_transform(ps, st_crs(year))
gf<- st_transform(gf, st_crs(year))
aoi<- st_transform(aoi, st_crs(year))



mapview(ps, col.regions="red") + 
  mapview(gf, col.regions="blue") +
  mapview(aoi, col.regions="green")

# Crop to aoi
year_aoi<- st_crop(year, aoi)
agent_aoi<- st_crop(agent, aoi)
sev_aoi<- st_crop(sev, aoi)


  mapview(aoi, col.regions="green")
    mapview(agent_aoi)

# 
    
# extract at nfi plots 
dmapx_year<-st_extract(x=year_aoi, at=ps)
dmapx_sev<-st_extract(x=sev_aoi, at=ps)
dmapx_agent<-st_extract(x=agent_aoi, at=ps)

names(dmapx_year) <- c("dmap_year", "geometry")
names(dmapx_sev) <- c("dmap_sev", "geometry")
names(dmapx_agent) <- c("dmap_agent", "geometry")

# add to ps
ps$dmap_year <- dmapx_year$dmap_year
ps$dmap_sev <- dmapx_sev$dmap_sev
ps$dmap_agent <- dmapx_agent$dmap_agent


# checking
ps_dt <- data.table(ps)
ps_dt[, table(dmap_year)]
ps_dt[V_killedstorm>=10, hist(dmap_year)]
ps_dt[V_killedstorm>=20, hist(dmap_year)]
ps_dt[V_killedstorm>=30, hist(dmap_year)]


ps_dt[V_killedstorm>=10, table(dmap_year, useNA = "ifany")]
ps_dt[V_killedstorm>=20, table(dmap_year, useNA = "ifany")]
ps_dt[V_killedstorm>=30, table(dmap_year, useNA = "ifany")]

ps_freqplot <- ps_dt[V_killedstorm>=10, sum(dmap_agent==3), by=dmap_year]

ps_freqplot[is.na(V1), V1:=0]

ps_freqplot_all <- data.table(dmap_year=1986:2020, xyz=99)
setkey(ps_freqplot_all, dmap_year)
setkey(ps_freqplot, dmap_year)

ps_freqpf<- ps_freqplot[ps_freqplot_all,]

ps_freqpf[is.na(V1), V1:=0]
library(ggplot2)


nrow(ps_dt[V_killedstorm>=10,])
ps_dt[V_killedstorm>=10 & is.na(dmap_year),]
nrow(ps_dt[V_killedstorm>=10 & is.na(dmap_year),])
ps_dt[V_killedstorm>=10 & is.na(dmap_year), hist(V_killedstorm)]
ps_dt[V_killedstorm>=10 & !is.na(dmap_year), hist(V_killedstorm)]

ps_dt[V_killedstorm>=10, dmap_sev]
# plot(ps_dt[V_killedstorm>=10 & dmap_year>2000, dmap_sev]~ps_dt[V_killedstorm>=10 & dmap_year>2000, dmap_sev]


p_dmap.harv_ps<- ggplot(data=ps_freqpf, aes(x=dmap_year, y=V1/0.84))+
  geom_smooth()+
  geom_point()+
  xlab("year")+
  ylab("% of plots harvested per year")+
  ggtitle("Intensively disturbed NFI plots (N=84):\n % harvested per year according to Senf disturbance map")+
  geom_vline(xintercept=2001, col="red")

p_dmap.harv_ps

ps_freqpf[dmap_year<2001, mean(V1)]
ps_freqpf[dmap_year%in%(2001:2005), mean(V1)]
ps_freqpf[dmap_year%in%(2001:2020), mean(V1)]


# resume: clear increase in/after 2001, but can this be considered salvage logging? No disturbance indicated for 2002,2003...
# note: another storm event in 2012 might have hit the region as well

ps_dt[V_killedstorm>=10, table(dmap_agent, useNA = "ifany")]# 50% of >10m3 distplots not indicated as disturbed at all btw 1986 and 2020


ggsave(p_dmap.harv_ps, file="plots/p_dmap.harv_ps_v0.1.pdf", width=16*0.7, height=9*0.7)

?geom_smooth

ps_dt[V_killedstorm>=10, table(dmap_agent, useNA = "ifany")]
ps_dt[V_killedstorm>=20, table(dmap_agent, useNA = "ifany")]
ps_dt[V_killedstorm>=30, table(dmap_agent, useNA = "ifany")]

# no wind disturbances, only harvests!

ps_dt[V_killedstorm>=30, table(dmap_sev, useNA = "ifany")]



ps_dt[V_killedstorm>=10 & dmap_year>=2001 & dmap_year<=2005, .(V_killedstorm, dmap_year)]

ps_dt[order(-V_killedstorm), .(V_killedstorm, dmap_year)][1:100,]
ps_dt[order(-V_killedstorm), !is.na(dmap_year), .(V_killedstorm, dmap_year)][1:100,]


ps_dt[V_killedstorm>=10 & dmap_year>=2001 & dmap_year<=2005, .(V_killedstorm, dmap_year)]
ps_dt[V_killedstorm>=10 & dmap_year<2001, mean(V_killedstorm)]
ps_dt[V_killedstorm>=10 & dmap_year>=2001 & dmap_year<=2005,  mean(V_killedstorm)]
ps_dt[V_killedstorm>=10 & dmap_year>2005,  mean(V_killedstorm)]

ps_dt[V_killedstorm>=10 & dmap_year<2001, hist(V_killedstorm, breaks=15)]
ps_dt[V_killedstorm>=10 & dmap_year>=2001 & dmap_year<=2005,  hist(V_killedstorm, breaks=30)]
ps_dt[V_killedstorm>=10 & dmap_year>2005,  hist(V_killedstorm, breaks=9)]

## --> definitely higher in 2001-2005
# not really conclusive.
ps_dt[V_killedstorm>=10 & dmap_year>2005,  table((V_killedstorm, breaks=9)]








