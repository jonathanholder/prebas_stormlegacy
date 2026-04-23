
library(data.table)
library(ggplot2)

cntr=0
for(dharvx in seq(0.4, 0.9, 0.1)){
  for(mgmtreactx in c(T, F)){
# dharvx=0.4
# mgmtreactx=T
#load("plots/plotobjs_absolute__dynharv.yasso.v1_7re5ru_dharv0.9_mreactTRUE_dist_mgmtreact.Rdata")
load(paste0("plots/plotobjs_absolute__dynharv.yasso.v1_7re5ru_dharv", dharvx, "_mreact", mgmtreactx, "_dist_mgmtreact.Rdata"))

# str(sumdt)
#sumdt[year>4 & scen=="dist" & subset=="all", v, by=.(run, year)]
#sumdt[year>4 & scen=="dist" & subset=="all", v, by=.(run, year)]-sumdt[year>4 & scen=="nodist", v, by=.(run, year)]
# 
# diffdt0 <- sumdt[subset=="all", .(year, run, scen, v)]
# 
# diffdt

setkey(sumdt, scen, run, year, subset)


diffdt1 <- sumdt[subset=="all" & scen=="dist", .(year, run, v)]

setnames(diffdt1, "v", "v_d1")


diffdt2 <- sumdt[subset=="all" & scen=="nodist", .(year, run, v)]

setkey(diffdt1, year, run)
setkey(diffdt2, year, run)
diffdt <- diffdt1[diffdt2, ]

setnames(diffdt, "v", "v_d0")


diffdt[, vdiff:=v_d1-v_d0]

diffdt[, mgmtreact:=mgmtreactx]
diffdt[, dharv:=dharvx]


if(cntr==0) diffdt_all <- diffdt
if(cntr>0) diffdt_all  <- rbind(diffdt_all, diffdt)
cntr=cntr+1


  }
}


diffdt_all[year>2002, mean(vdiff), by=.(run, mgmtreact, dharv)]








# 2 cols for dist/nodist
d1col = "#F18B00FF"
d0col = "#00778BFF"
dcols = c(d0col, d1col)
# show_col(pal_hue(h.start=30, l=40)(2))

####### P2 #######
# TOT C + BIOM C + SOIL C

p_vdiff2 <- ggplot()+
  stat_summary(data=diffdt_all[year>2002, mean(vdiff), by=.(run, mgmtreact, dharv)]
               , fun=median, geom="line", aes(y=V1, x=as.factor(dharv), col=mgmtreact, group=mgmtreact))+
  geom_boxplot(data=diffdt_all[mgmtreact==F & year>2002, mean(vdiff), by=.(run, mgmtreact, dharv)], aes(y=V1, x=as.factor(dharv), col="FALSE"))+
  geom_boxplot(data=diffdt_all[mgmtreact==T & year>2002, mean(vdiff), by=.(run, mgmtreact, dharv)], aes(y=V1, x=as.factor(dharv), col="TRUE"))+
  ylab("perturbation (mean annual difference in V)")+
  xlab("dharv level")+
  scale_colour_manual(name="management reaction", breaks=c(T,F), labels=(c("true", "false")), values=c(dcols))+
  theme_light()+
  ylim(-2.5, 0)+
geom_hline(yintercept=0, col="red", linetype=2, linewidth=1)  #theme(legend.position = "none")

p_vdiff2
ggsave(p_vdiff2, file="plots/perdturbationdemo_v_v0.1.pdf", width=16*0.7, height=9*0.7)

ggplot(data=diffdt_all[, mean(vdiff), by=.(mgmtreact, dharv, year)], aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact))+
    geom_line()



ggplot(data=diffdt_all[, mean(vdiff), by=.(mgmtreact, dharv, year)], aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact))+
  geom_line()+
  ylab("Difference in V (undisturbed as baseline)")



1.8*2616*1612







### frombrosock plotting:
p_c_biom <- ggplot(data=sumout_st[admix!=0.01 & year>90, sum(biom_c*nsites, na.rm=T)/nplots/10/1000, by=.(admix, run, dist)], aes(y=V1, x=as.factor(admix), col=as.factor(dist)))+
  stat_summary(fun=mean, geom="line", aes(group=dist)) +
  geom_boxplot(data=sumout_st[dist==0 & admix!=0.01 & year>90, sum(biom_c*nsites, na.rm=T)/nplots/10/1000, by=.(admix, run, dist)], aes(y=V1, x=as.factor(admix), col="0"))+
  geom_boxplot(data=sumout_st[dist==1 & admix!=0.01 & year>90, sum(biom_c*nsites, na.rm=T)/nplots/10/1000, by=.(admix, run, dist)], aes(y=V1, x=as.factor(admix), col="1"))+
  ylab("average C (t/ha)")+
  xlab("admixture level")+
  scale_colour_manual(name="wind disturbances", breaks=c(1,0), labels=(c("true", "false")), values=c(dcols))+
  theme_light()+
  theme(legend.position = "none")

#ylim(cmin, cmax)
#ggtitle("Average biomass C stock ~ admixture level (last 10 years, sitetypes 1-3)")
p_c_bio

##m 



library(ggplot2)

diffdt[, sum(vdiff)/96, by=run]

ggplot(diffdt[year>1998+5], aes(x=year, y=vdiff, col=as.factor(run)))+
  geom_line()


ggplot(diffdt[year>1998+5, vdiff:=mean(vdiff), by=year], aes(x=year, y=vdiff))+
  geom_line()




sumdt[subset=="all", .(year, run, scen, v)]
sumdt[subset=="all" & scen=="dist", v]

dcast()