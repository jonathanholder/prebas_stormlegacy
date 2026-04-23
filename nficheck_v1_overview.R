dat <- fread("data/resonate-case-inputs-and-storm.txt")


# create plot ID
# check nrows etc.
dat[, dummyid:=paste(x, y)]
nrow(dat)/dat[, length(unique(dummyid))]
# 1717 plots with 6 layers each
dat[, id:=rep(1:1717, each=6)]

# easy-to-use var names (additional)
#dat[, Species:=ifelse(is.na(Species), 0, Species)]

dat[, spec:=Species]
dat[, h:=Hpredicted_rf]
dat[, d:=D]
dat[, ba:=BA]
dat[, layer:=Layer]


dat[, layerstat:=ifelse(Layer<4, "dominant", "understorey")]


ggplot(data=dat, aes(x=D, y=Hpredicted_rf, col=as.factor(Species)))+
  geom_point()

ggplot(data=dat, aes(x=D, y=Hpredicted_rf, col=as.factor(Layer)))+
  geom_point()

ggplot(data=dat, aes(x=D, y=Hpredicted_rf, col=layerstat))+
  geom_point()

# note: dominant/understorey distinction not realy consistent; quite a few occasions where layer 4:6 large -- seed trees? (smaller layer the one in focus/managed, 'understorey' = seed trees etc?)

ggplot(data=dat, aes(y=Hpredicted_rf, x=N_killedstorm, col=as.factor(Species)))+
  geom_point(alpha=0.5)

ggplot(data=dat, aes(y=Hpredicted_rf, x=N_killedstorm, col=as.factor(Layer)))+
  geom_point(alpha=0.5)



dat[D>25 &layerstat=="understorey",]

checklayerstatex <- c(9,22,25,29,10,124)
dat[id%in%checklayerstatex,]
dat[id==9,]



dat[is.na(Species), Species:=0]
# reduce to prebas input, check that on its own for a start
pin <- dat[, .(id, Species, Hpredicted_rf, D, BA, Layer)]








hist(pin[, sum(BA), by=id]$V1)
pin[1:18,]
  
# ? id==2: two birch layers which only differ in BA
# could be e.g. aspen that has gotten converted to birch
# shouldn't be problematic, though -- check if the output differs between 1 and 2 layer prebas run

# turns out it is, see nficheck_ident.layers.basplit_prebastest.R

# check cases here

# identify ids with multiple identical hs (calculated from d & spec)
check_dlayers<- dat[d>0, length(unique(h))==1 & sum(h)!=h, by=.(id, Species, layerstat)]
check_dlayers[V1==T,]
idstocheck <- check_dlayers[V1==T, id]


length(idstocheck)

dat[id%in%idstocheck & !is.na(d) & d>0, .(id, spec, d, h, ba, layer)][1:100]

# 
# 
# dat[id==533,]
# 
# chk_dl<- dat[!is.na(D) & D>0, length(unique(D))>1, by=id]
# 
# 
# dat[D>0,length(unique(D))>1, by=.(id, Species, layerstat)]
# 
# 
# check_dlayers[, table(V1)]
# check_dlayers[V1>1,]
# 
# 
# 
# ids_dlayer<- check_dlayers[V1>1, id]
# 
# 
# dat[id%in%ids_dlayer, .(Species, Layer, D, Hpredicted_rf, BA, id)]
# 
# 
