# PREPARING SITE
# for resonate kokemäenjoki runs

# get transect run soil init per sitetype from transect runs

transectno <- 2 #transect location (1:7)

for(st in 1:5){
  trun<- TransectRun(SiteType=st)
  if(st==1) siteinfo <- trun$siteInfo[transectno,]
  if(st>1) siteinfo <- rbind(siteinfo, trun$siteInfo[transectno,])
}
siteinfo
# this procudes just 10 cols, sufficient for transect runs, but not for multiprebas directly:

#colnames(siteInfo) <- c("siteID", "climID", "siteType", "SWinit", "CWinit", 
#                        "SOGinit", "Sinit", "nLayers", "nSpecies", "soildepth", 
#                       "effective field capacity", "permanent wilting point")

# get sitetype per plot

si_nfi <- dat[, mean(sitetype), by=id]
names(si_nfi) <- c("siteID", "siteType")
si_nfi[siteType==7, siteType:=5] # sitetype 7 not in prebas framework, allocate to 5 for now

# allocate transect run data to nfi sitetype
si_tr <- data.table(siteinfo)
si_tr$siteID <- NULL
si<- merge(si_nfi, si_tr, by="siteType")
si

# add two missing cols
si[, nLayer:=6]
si[, nSpecies:=dat[spec!=0 & !is.na(spec), length(unique(spec)), by=id]$V1]
# and reorder
setcolorder(si, c(2,3,1,4,5,6,7,11,12,8,9,10))
siteInfo <- as.matrix(si)


