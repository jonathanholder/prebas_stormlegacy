
av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")


scen1name <- "dist_regr_fxba"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- "_fxba2_rerun" #leave empty "" or use leading _
runx=1
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
mout <- pout$multiOut
p<- which(mout[,1, "species", ,1]==1)
s<- which(mout[,1, "species", ,1]==2)
b<- which(mout[,1, "species", ,1]==3)
totvol_p <- sum(mout[,1, "V", ,1][p], na.rm=T)
totvol_s <- sum(mout[,1, "V", ,1][s], na.rm=T)
totvol_b <- sum(mout[,1, "V", ,1][b], na.rm=T)

totvol <- totvol_p+totvol_s+totvol_b


specshares<- data.table(species=c("Scots pine", "Norway spruce", "Silver birch\n& other dec." ), specshare=c(totvol_p/totvol, totvol_s/totvol, totvol_b/totvol ), something=c(5,4,3))


p_specshare <- ggplot(data=specshares, aes(x=species, y=specshare*100, fill=species))+
         geom_bar(stat="identity", width=0.6)+
  theme(legend.position = "none")+
  #coord_flip()+
  xlab("")+
  ylab("Growing stock share (%)")+
  ylim(0,50)+
  theme_minimal()+
  theme(legend.position="none")

p_specshare

#ggsave(p_specshare, file="plots/csFI_p_specshare2.png", width= 8, height=1.2)
ggsave(p_specshare, file="plots/csFI_p_specshare2.png", width= 3, height=2.5)

