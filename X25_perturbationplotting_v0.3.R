library(data.table)
library(ggplot2)

addinfxx <- "thin+_krein1.5_cclim0.8_cclimbug.fixed"
nruns <- 8
nrepl=7
cntr=0
for(dharvx in seq(0.4, 0.9, 0.1)){
  for(mgmtreactx in c(T, F)){
    # dharvx=0.4
    # mgmtreactx=T
    #load("plots/plotobjs_absolute__dynharv.yasso.v1_7re5ru_dharv0.9_mreactTRUE_dist_mgmtreact.Rdata")
    #load(paste0("plots/plotobjs_absolute__dynharv.yasso.v1_7re5ru_dharv", dharvx, "_mreact", mgmtreactx, "_dist_mgmtreact.Rdata"))
    load(paste0("plots/plotobjs_absolute__", addinfxx, "_", nrepl, "re", nruns, "ru_dharv", dharvx, "_mreact", mgmtreactx, "_dist_mgmtreact.Rdata"))
    # str(sumdt)
    #sumdt[year>4 & scen=="dist" & subset=="all", v, by=.(run, year)]
    #sumdt[year>4 & scen=="dist" & subset=="all", v, by=.(run, year)]-sumdt[year>4 & scen=="nodist", v, by=.(run, year)]
    #
    # diffdt0 <- sumdt[subset=="all", .(year, run, scen, v)]
    #
    # diffdt
    setkey(sumdt, scen, run, year, subset)
    #diffdt1 <- sumdt[subset=="all" & scen=="dist", .(year, run, v)]
    diffdt1 <- sumdt[scen=="dist", .(year, run, subset, v)]
    setnames(diffdt1, "v", "v_d1")
    #diffdt2 <- sumdt[subset=="all" & scen=="nodist", .(year, run, v)]
    diffdt2 <- sumdt[scen=="nodist", .(year, run, subset, v)]
    setkey(diffdt1, year, run, subset)
    setkey(diffdt2, year, run, subset)
    diffdt <- diffdt1[diffdt2, ]
    setnames(diffdt, "v", "v_d0")
    diffdt[, vdiff:=v_d1-v_d0]
    diffdt[, mgmtreact:=mgmtreactx]
    diffdt[, dharv:=dharvx]
    if(cntr==0) diffdt_all <- diffdt
    if(cntr>0) diffdt_all  <- rbind(diffdt_all, diffdt)
    cntr=cntr+1
    print(paste0("scen ", cntr, " of 12 read"))
  }
}

ggplot(data=diffdt_all[dharv==0.4 & mgmtreact==T & subset=="all", ], aes(x=year, y=vdiff, col=as.factor(run)))+
  geom_line()




p_v_difftemp <- ggplot(data=diffdt_all[subset=="all", mean(vdiff), by=.(year, dharv, mgmtreact)], aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact))+
  geom_line()

ggsave(p_v_difftemp, file="plots/manual/p_v_difftemp_v1.pdf", width=16*0.7, height=9*0.7)

# 
# ggplot(data=diffdt_all[dharv==0.9 & mgmtreact==T & subset=="all", ], aes(x=year, y=vdiff, col=as.factor(run)))+
#   geom_line()
# 
# ggplot(data=diffdt_all[dharv==0.4 & mgmtreact==F & subset=="all", ], aes(x=year, y=vdiff, col=as.factor(run)))+
#   geom_line()
# 
# 
# ggplot(data=diffdt_all[dharv==0.9 & mgmtreact==F & subset=="all", ], aes(x=year, y=vdiff, col=as.factor(run)))+
#   geom_line()
# 




diffdt_all[year>2002, mean(vdiff), by=.(run, mgmtreact, dharv)]
# 2 cols for dist/nodist
d1col = "#F18B00FF"
d0col = "#00778BFF"
dcols = c(d0col, d1col)
# show_col(pal_hue(h.start=30, l=40)(2))
####### P2 #######
# TOT C + BIOM C + SOIL C
p_vdiff2 <- ggplot()+
  stat_summary(data=diffdt_all[subset=="all" & year>2002, mean(vdiff), by=.(run, mgmtreact, dharv)]
               , fun=median, geom="line", aes(y=V1, x=as.factor(dharv), col=mgmtreact, group=mgmtreact))+
  geom_boxplot(data=diffdt_all[subset=="all" & mgmtreact==F & year>2002, mean(vdiff), by=.(run, mgmtreact, dharv)], aes(y=V1, x=as.factor(dharv), col="FALSE"))+
  geom_boxplot(data=diffdt_all[subset=="all" & mgmtreact==T & year>2002, mean(vdiff), by=.(run, mgmtreact, dharv)], aes(y=V1, x=as.factor(dharv), col="TRUE"))+
  ylab("perturbation (mean annual difference in V)")+
  xlab("dharv level")+
  scale_colour_manual(name="management reaction", breaks=c(T,F), labels=(c("true", "false")), values=c(dcols))+
  theme_light()+
  ylim(-1.5, 0.2)+
  geom_hline(yintercept=0, col="red", linetype=2, linewidth=1)  #theme(legend.position = "none")
p_vdiff2
ggsave(p_vdiff2, file="plots/manual/perturbationdemo_v_v1.pdf", width=16*0.7, height=9*0.7)
ggplot(data=diffdt_all[subset=="all", mean(vdiff), by=.(mgmtreact, dharv, year)], aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact))+
  geom_line()+
  ylab("Difference in V (undisturbed as baseline)")



diffdt
ggplot()+
  geom_area(data=diffdt_all[dharv==0.5 & mgmtreact==T & subset=="dist_0", mean(vdiff)*0.7, by=.(year)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
  geom_area(data=diffdt_all[dharv==0.5 & mgmtreact==T & subset=="dist_all", mean(vdiff)*0.3, by=.(year)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)


# 
# p_vdiff_dist01_mreactF<- ggplot()+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
#   facet_wrap(~dharv)+
#   ggtitle("mgmtreact=FALSE")
# ggsave(p_vdiff_dist01_mreactF, file="plots/p_vdiff_dist01_mreactF_v1.pdf", width=16*0.7, height=9*0.7)
# p_vdiff_dist01_mreactF<- ggplot()+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
#   facet_wrap(~dharv)+
#   ggtitle("mgmtreact=FALSE")
# p_vdiff_dist01_mreactF


p_vdiff_dist01_mreactF<- ggplot()+
  geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
  geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
  facet_grid(cols=vars(dharv), rows=NULL)+
  ggtitle("mgmtreact=FALSE")+
  scale_x_continuous(breaks = c(2000,2050,2100))

p_vdiff_dist01_mreactF
ggsave(p_vdiff_dist01_mreactF, file="plots/manual/p_vdiff_dist01_mreactF_v1.pdf", width=16*0.7, height=9*0.7)


p_vdiff_dist01_mreactT<- ggplot()+
  geom_area(data=diffdt_all[mgmtreact==T & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
  geom_area(data=diffdt_all[mgmtreact==T & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
  facet_grid(cols=vars(dharv), rows=NULL)+
  ggtitle("mgmtreact=TRUE")+
  scale_x_continuous(breaks = c(2000,2050,2100))
p_vdiff_dist01_mreactT

ggsave(p_vdiff_dist01_mreactT, file="plots/manual/p_vdiff_dist01_mreactT_v1.pdf", width=16*0.7, height=9*0.7)



library(ggpubr)
p_vdiff_dist01_all<- ggarrange(p_vdiff_dist01_mreactF, p_vdiff_dist01_mreactT, nrow=2, ncol=1, common.legend = T)

p_vdiff_dist01_all

ggsave(p_vdiff_dist01_all, file="plots/manual/p_vdiff_dist01_mreactALL_v1.pdf", width=16, height=9)


diffdt_all[, dharv:=as.factor(dharv)]

nrow(disttab)/2616

p_vdiff_dist01_mreactF_s<- ggplot()+
  geom_area(data=diffdt_all[dharv%in%c(0.5,0.7,0.9) & mgmtreact==F & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
  geom_area(data=diffdt_all[dharv%in%c(0.5,0.7,0.9) & mgmtreact==F & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
  facet_grid(cols=vars(dharv), rows=NULL)+
  ggtitle("mgmtreact=FALSE")+
  scale_x_continuous(breaks = c(2000,2050,2100))

p_vdiff_dist01_mreactF_s
ggsave(p_vdiff_dist01_mreactF_s, file="plots/manual/p_vdiff_dist01_mreactF_v1.pdf", width=16*0.7, height=9*0.7)


p_vdiff_dist01_mreactT_s<- ggplot()+
  geom_area(data=diffdt_all[dharv%in%c(0.5,0.7,0.9) & mgmtreact==T & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
  geom_area(data=diffdt_all[dharv%in%c(0.5,0.7,0.9) & mgmtreact==T & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
  facet_grid(cols=vars(dharv), rows=NULL)+
  ggtitle("mgmtreact=TRUE")+
  scale_x_continuous(breaks = c(2000,2050,2100))
p_vdiff_dist01_mreactT_s

ggsave(p_vdiff_dist01_mreactT_s, file="plots/manual/p_vdiff_dist01_mreactT_s_v1.pdf", width=16*0.7, height=9*0.7)



library(ggpubr)
p_vdiff_dist01_all_s<- ggarrange(p_vdiff_dist01_mreactF_s, p_vdiff_dist01_mreactT_s, nrow=2, ncol=1, common.legend = T)

p_vdiff_dist01_all_s

ggsave(p_vdiff_dist01_all_s, file="plots/manual/p_vdiff_dist01_mreactALL_s_v1.pdf", width=16, height=9)



