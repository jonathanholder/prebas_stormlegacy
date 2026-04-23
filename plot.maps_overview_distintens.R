# plotting overview and storm dist intensity maps
source("r/nfi9_gapfilling.pstorm_v1.1.R")

library(sf)
library(mapview)
aoi_concave_bfd2 <- st_read("data/aoi_concave_bfd2.gpkg")
fc <- st_read("adddata/fcentres_nosea.gpkg")
fc2 <- st_read("/scratch/project_2000994/jholder/resonate_cs1/prebastest/adddata/forestcentres_borders")
mapview(fc2, label=fc2$MKESKUS)+aoi_concave_bfd2
mapview(fc)




nrow(fc)
fc

map_intensity_all <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=fi2) +
  geom_sf(data=aoi_concave_bfd2, col="red", fill="white", size=0.6, alpha=0.8) +
  geom_sf(data=pssf2[pssf$layer==1 & pssf$V_killedstorm<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
  geom_sf(data=pssf2[pssf$layer==1 & pssf$V_killedstorm>0,], aes( col="dist", size=V_killedstorm), shape=19, alpha=0.3)+
  geom_sf(data=n9sf2[n9sf2$gapf_vkilled<=0,], aes( col="nodist"), shape=19, alpha=0.3)+
  geom_sf(data=n9sf2[n9sf2$gapf_vkilled>0,], aes( col="dist", size=gapf_vkilled), shape=19, alpha=0.3)+
  
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "bl", width_hint = 0.5)+
  # geom_sf(data=st_intersection(st_as_sf(n9.1), aoi_concave_bfd), shape=3, size=3, col="darkblue", alpha=0.2)+
  #geom_point(data=dat[layer==1 & V_killedstorm<=0,], aes(x=x, y=y, size=V_killedstorm, col="nodist"), shape=19, alpha=0.3)+
  #geom_point(data=dat[layer==1 & V_killedstorm>0,], aes(x=x, y=y, size=V_killedstorm, col="dist"), shape=19, alpha=0.3)+
  
  
  xlim(185000, 500000) +
  ylim(6600000, 7050000)+
  scale_colour_manual(values=c(nodist="green", dist="magenta"), name="", labels=c(nodist="undisturbed", dist="wind disturbance"))+  
  #  scale_shape_manual(values=c(nodist=16, dist=16, nodist_gapf=19, dist_gapf=19), name="", labels=c(nodist="undisturbed", dist="wind disturbance", nodist_gapf="undisturbed (gapfilled)", dist_gapf="wind disturbance (gapfilled)"))+
  
  scale_size_continuous(range=c(1,8), name="V of killed trees (m3/ha)")+
  ylab("")+
  xlab("")+
  ggtitle("Wind disturbance intensity (2000)")+
  theme_bw()+
  theme(legend.position="bottom", legend.direction="vertical")

map_intensity_all

ggsave(map_intensity_all, file="plots/map_distintens_ps+gapf.v0.1.png", width=4.5, height=8)


library(ggmap)
library(sf)
library("rnaturalearth")
library("rnaturalearthdata")
cntrs <- ne_countries(scale = "medium", country=c("finland","sweden", "estonia", "russia", "norway", "latvia", "lithuania", "poland"), returnclass = "sf")

#?ne_countries

####

map_overview <- ggplot()+ 
  coord_sf(crs = st_crs(3067)) +
  
  geom_sf(data=cntrs) +
  geom_sf_text(data = cntrs, aes(label = name), col="black")+
  geom_sf(data=aoi_concave_bfd2, col="red", fill="white", size=0.8, alpha=0.8) +
  
  #geom_sf(data=koke, fill = "darkgreen", alpha = 0.2) +
  annotation_scale(location = "br", width_hint = 0.5)+
  xlim(12, 33) +
  ylim(58.1, 70.5) +
  geom_text(aes(x=31.5, y=61), label="Russia") +
  geom_text(aes(x=24, y=69.5), label="Norway") +
  xlab("")+
  ylab("")+
  theme_bw()

# xlim(185000, 500000) +
#  ylim(6600000, 7050000)
map_overview

ggsave(map_overview, file="plots/map_overview_north_v1.png", width=4.5, height=8)

 
resonate.csFI_map<- ggarrange(map_overview, map_intensity_all, nrow=1, ncol=2)+ bgcolor("White")

ggsave(resonate.csFI_map, file="plots/resonate.csFI_map.png", width=9, height=8)

