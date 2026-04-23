# following ba through processing chain
# first: run first nfi processing script until kaid is established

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



######### END INI>TIAL PROCESSING SCRIPT

# kaid can be retrieved from protected areas table:

pareatab<- fread("data/protectedareas_idtab.csv") #protected areas flag #retrieved

pareatab[, kaid]
ps2 <- ps[kaid%in%pareatab[, kaid],]
length(unique(ps2$id)) #just checking, fine!

ps2[, sum(ba, na.rm=T), by=kaid]

ba_checktab<- pareatab[, .(id, kaid)]


# next steps: uuuhm, hold on, this is the post storm data, what i need is the nfi 9 data. dammit.
# aanyway, what should be done: 
# - retrieve nfi9 data by kaid form pareatab, total ba by site, compare withe 






