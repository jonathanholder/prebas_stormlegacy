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
    #diffdt1 <- sumdt[subset=="all" & scen=="dist", .(year, run, cstock_standing)]
    diffdt1 <- sumdt[scen=="dist", .(year, run, subset, cstock_standing)]
    setnames(diffdt1, "cstock_standing", "cstock_standing_d1")
    #diffdt2 <- sumdt[subset=="all" & scen=="nodist", .(year, run, v)]
    diffdt2 <- sumdt[scen=="nodist", .(year, run, subset, cstock_standing)]
    setkey(diffdt1, year, run, subset)
    setkey(diffdt2, year, run, subset)
    diffdt <- diffdt1[diffdt2, ]
    setnames(diffdt, "cstock_standing", "cstock_standing_d0")
    diffdt[, cstock_standing_diff:=cstock_standing_d1-cstock_standing_d0]
    diffdt[, mgmtreact:=mgmtreactx]
    diffdt[, dharv:=dharvx]
    if(cntr==0) diffdt_all <- diffdt
    if(cntr>0) diffdt_all  <- rbind(diffdt_all, diffdt)
    cntr=cntr+1
    print(paste0("scen ", cntr, " of 12 read"))
  }
}

ggplot(data=diffdt_all[dharv==0.4 & mgmtreact==T & subset=="all", ], aes(x=year, y=cstock_standing_diff, col=as.factor(run)))+
  geom_line()
ggplot(data=diffdt_all[dharv==0.9 & mgmtreact==T & subset=="all", ], aes(x=year, y=cstock_standing_diff, col=as.factor(run)))+
  geom_line()

# 
# 
# p_cstock_standing_difftemp<- ggplot()+
#   geom_line(data=diffdt_all[subset=="all", mean(cstock_standing_diff), by=.(year, dharv, mgmtreact)],aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact))+
#   geom_point(data=diffdt_all[subset=="all" & year==2097, mean(cstock_standing_diff), by=.(year, dharv, mgmtreact)],aes(x=year, y=V1, col=as.factor(dharv), shape=as.factor(dharv)))+
#   
#   ggtitle("cstock_standing")+
#   ylab("mean difference in biomass C (t/ha)")+
#   scale_color_discrete(name="harvest intensity")
# p_cstock_standing_difftemp
# 
# 
# p_cstock_standing_difftemp <- ggplot()+
#   geom_line(
#     data=diffdt_all[subset=="all", mean(cstock_standing_diff), by=.(year, dharv, mgmtreact)],
#     aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact)
#   )+
#   geom_point(
#     data=diffdt_all[subset=="all" & year==2097, mean(cstock_standing_diff), by=.(year, dharv, mgmtreact)],
#     aes(x=2100, y=V1, col=as.factor(dharv), shape=as.factor(dharv)), size=2.5 )+
#  
#   ggtitle("cstock_standing")+
#   ylab("mean difference in biomass C (t/ha)")+
#   scale_color_discrete(name="harvest intensity")+
#   scale_shape_discrete(name="harvest intensity")+
#   guides(
#     color = guide_legend(override.aes = list(shape = 16)),
#     shape = "none"
#   )
# 
# p_cstock_standing_difftemp

# NOTE: adjust x of symbols to avoid overlap once the plots are final!
# (should be a bit more evenly spaced with more runs...)

p_cstock_standing_difftemp <- ggplot()+
  geom_line(
    data=diffdt_all[subset=="all", mean(cstock_standing_diff), by=.(year, dharv, mgmtreact)],
    aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact)
  )+
  geom_point(
    data=diffdt_all[subset=="all" & year==2097, mean(cstock_standing_diff), by=.(year, dharv, mgmtreact)],
    aes(x=year, y=V1, col=as.factor(dharv), shape=as.factor(dharv)), size=2)+
  ggtitle("cstock_standing")+
  ylab("mean difference in biomass C (t/ha)")+
  scale_color_discrete(name="harvest intensity")+
  scale_shape_manual(name="harvest intensity", values=c(1,2,3,4,5,6))+

  guides(
    color = guide_legend(override.aes = list(shape = c(1, 2, 3, 4, 5, 6)) ),
    shape = "none")

p_cstock_standing_difftemp



ggsave(p_cstock_standing_difftemp, file="plots/manual/p_cstock_standing_difftemp_v1.pdf", width=16*0.5, height=9*0.5)


# ggplot(data=diffdt_all[dharv==0.9 & mgmtreact==T & subset=="all", ], aes(x=year, y=vdiff, col=as.factor(run)))+
#   geom_line()
# 
# ggplot(data=diffdt_all[dharv==0.4 & mgmtreact==F & subset=="all", ], aes(x=year, y=vdiff, col=as.factor(run)))+
#   geom_line()
# 
# 
# ggplot(data=diffdt_all[dharv==0.9 & mgmtreact==F & subset=="all", ], aes(x=year, y=vdiff, col=as.factor(run)))+
#   geom_line()



#diffdt_all[year>2002, mean(cstock_standing_diff), by=.(run, mgmtreact, dharv)]
# 2 cols for dist/nodist
d1col = "#F18B00FF"
d0col = "#00778BFF"
dcols = c(d0col, d1col)
# show_col(pal_hue(h.start=30, l=40)(2))
####### P2 #######
# TOT C + BIOM C + SOIL C
p_cstock_standing_diff2 <- ggplot()+
  stat_summary(data=diffdt_all[subset=="all" & year>2002, mean(cstock_standing_diff), by=.(run, mgmtreact, dharv)]
               , fun=median, geom="line", aes(y=V1, x=as.factor(dharv+0.1), col=mgmtreact, group=mgmtreact))+
  geom_boxplot(data=diffdt_all[subset=="all" & mgmtreact==F & year>2002, mean(cstock_standing_diff), by=.(run, mgmtreact, dharv)], aes(y=V1, x=as.factor(dharv+0.1), col="FALSE"))+
  geom_boxplot(data=diffdt_all[subset=="all" & mgmtreact==T & year>2002, mean(cstock_standing_diff), by=.(run, mgmtreact, dharv)], aes(y=V1, x=as.factor(dharv+0.1), col="TRUE"))+
  ylab("average cummulative perturbation (tC/ha/a)")+
  xlab("harvest intensity")+
  scale_colour_manual(name="management reaction", breaks=c(T,F), labels=(c("TRUE", "FALSE")), values=c(dcols))+
  theme_light()+
  geom_hline(yintercept=0, col="red", linetype=2)  #theme(legend.position = "none")
p_cstock_standing_diff2
ggsave(p_cstock_standing_diff2, file="plots/manual/perturbationdemo_cstock_standing_v1.pdf", width=16*0.7, height=9*0.7)

# 
# ggplot(data=diffdt_all[subset=="all", mean(cstock_standing_diff), by=.(mgmtreact, dharv, year)], aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact))+
#   geom_line()+
#   ylab("Difference in cstock_standing (undisturbed as baseline)")
# 

# 
# diffdt
# ggplot()+
#   geom_area(data=diffdt_all[dharv==0.5 & mgmtreact==T & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
#   geom_area(data=diffdt_all[dharv==0.5 & mgmtreact==T & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)


# 
# p_vdiff_dist01_mreactF<- ggplot()+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
#   facet_wrap(~dharv)+
#   ggtitle("mgmtreact=FALSE")
# ggsave(p_vdiff_dist01_mreactF, file="plots/p_vdiff_dist01_mreactF_v0.2.pdf", width=16*0.7, height=9*0.7)
# p_vdiff_dist01_mreactF<- ggplot()+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
#   facet_wrap(~dharv)+
#   ggtitle("mgmtreact=FALSE")
# p_vdiff_dist01_mreactF


p_cstock_standing_diff_dist01_mreactF<- ggplot()+
  geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
  geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
  facet_grid(cols=vars(dharv), rows=NULL)+
  ggtitle("mgmtreact=FALSE")+
  scale_x_continuous(breaks = c(2000,2050,2100))

p_cstock_standing_diff_dist01_mreactF
ggsave(p_cstock_standing_diff_dist01_mreactF, file="plots/manual/p_cstock_standing_diff_dist01_mreactF_v1.pdf", width=16*0.7, height=9*0.7)


p_cstock_standing_diff_dist01_mreactT<- ggplot()+
  geom_area(data=diffdt_all[mgmtreact==T & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
  geom_area(data=diffdt_all[mgmtreact==T & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
  facet_grid(cols=vars(dharv), rows=NULL)+
  ggtitle("mgmtreact=TRUE")+
  scale_x_continuous(breaks = c(2000,2050,2100))
p_cstock_standing_diff_dist01_mreactT

ggsave(p_cstock_standing_diff_dist01_mreactT, file="plots/manual/p_cstock_standing_diff_dist01_mreactT_v1.pdf", width=16*0.7, height=9*0.7)



library(ggpubr)
p_cstock_standing_diff_dist01_all<- ggarrange(p_cstock_standing_diff_dist01_mreactF, p_cstock_standing_diff_dist01_mreactT, nrow=2, ncol=1, common.legend = T)

p_cstock_standing_diff_dist01_all

ggsave(p_cstock_standing_diff_dist01_all, file="plots/manual/p_cstock_standing_diff_dist01_mreactALL_v1.pdf", width=16, height=9)


