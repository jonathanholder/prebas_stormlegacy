library(data.table)
library(ggplot2)

## settings
## settings
addinfxx <- "cclim0.8_v1.1"
nruns <- 20
nrepl=7
cntr=0

plotscaler = 0.5

## read plotobjs of scen combinations

#for(dharvx in c(0.4, 0.6, 0.7, 0.8, 0.9,0.65)){ # mreactT, dhl5 timeout, exclude this for now
  for(dharvx in c(seq(0.4, 0.9, 0.1), 0.65)){ #reinstate once rerun 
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

diffdt_all[, dharv:=dharv+0.1]

#### PLOTTING ####

# 1: TEMPORAL DYNAMICS
p_cstock_standing_difftemp<- ggplot(data=diffdt_all[dharv!=0.75 & subset=="all", mean(cstock_standing_diff), by=.(year, dharv, mgmtreact)], aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact))+
  geom_hline(yintercept=0, linewidth=0.2)+
  geom_line()+
  # ggtitle("Total C")+
  ylab(bquote( ~Delta ~"average biomass C stocks (t C" ~ha^-1 ~")"))+
  scale_colour_discrete(name="harvest intensity")+
  scale_linetype_discrete(name="management reaction")+
  theme_light()


p_cstock_standing_difftemp
ggsave(p_cstock_standing_difftemp, file="plots/manual/p_cstock_standing_difftemp_v1.1.pdf", width=16*plotscaler, height=9*plotscaler)

# 2: C DEBT BOXPLOTS

#diffdt_all[year>2002, mean(cstock_standing_diff), by=.(run, mgmtreact, dharv)]
# 2 cols for dist/nodist
d1col = "#F18B00FF"
d0col = "#00778BFF"
dcols = c(d0col, d1col)
# show_col(pal_hue(h.start=30, l=40)(2))

# TOT C + BIOM C + SOIL C
p_cstock_standing_diff2 <- ggplot()+
  stat_summary(data=diffdt_all[dharv!=0.75 &subset=="all" & year>2002, mean(cstock_standing_diff), by=.(run, mgmtreact, dharv)]
               , fun=median, geom="line", aes(y=V1, x=as.factor(dharv), col=mgmtreact, group=mgmtreact))+
  geom_hline(yintercept=0, linewidth=0.2)+
  
  geom_boxplot(data=diffdt_all[dharv!=0.75 & subset=="all" & mgmtreact==F & year>2002, mean(cstock_standing_diff), by=.(run, mgmtreact, dharv)], aes(y=V1, x=as.factor(dharv), col="FALSE"))+
  geom_boxplot(data=diffdt_all[dharv!=0.75 & subset=="all" & mgmtreact==T & year>2002, mean(cstock_standing_diff), by=.(run, mgmtreact, dharv)], aes(y=V1, x=as.factor(dharv), col="TRUE"))+
  ylab("perturbation (mean annual difference in total C (t/ha))")+
  ylab(bquote("C debt (Average" ~Delta ~"biomass C stocks, t C" ~ha^-1~")"))+
  
  xlab("harvest intensity (share of recent growth)")+
  scale_colour_manual(name="management reaction", breaks=c(T,F), labels=(c("true", "false")), values=c(dcols))+
  theme_light()
  # geom_hline(yintercept=0, col="red", linetype=2)  #theme(legend.position = "none")
  # geom_hline(yintercept=0, linetype=2)  
p_cstock_standing_diff2
ggsave(p_cstock_standing_diff2, file="plots/manual/p_cstock_standing_perturbationbox_v1.1.pdf", width=16*plotscaler, height=9*plotscaler)

# 3: ABSORPTION


p_cstock_standing_diff_dist01_all_s<- ggplot()+
  geom_hline(yintercept=0, linewidth=0.2)+
  geom_area(data=diffdt_all[dharv%in%c(0.5,0.75,1) & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year, dharv, mgmtreact)], aes(x=year, y=V1, fill="undisturbed sites"), alpha=0.5)+
  geom_area(data=diffdt_all[dharv%in%c(0.5,0.75,1) & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year, dharv, mgmtreact)], aes(x=year, y=V1, fill="disturbed sites"), alpha=0.5)+
  facet_grid(cols=vars(dharv), rows=vars(mgmtreact), labeller = labeller(dharv = label_both, mgmtreact = label_both))+
  # ggtitle("Absorption")+
  scale_x_continuous(breaks = c(2000,2050,2100), limits = c(1998, 2104))+
  #geom_hline(yintercept=0)+  
ylab(bquote( ~Delta ~"Average total C stocks (t C" ~ha^-1 ~")"))+
  scale_fill_discrete(name="")+
  # theme(axis.text.x = element_text(angle = 0, vjust = 0, hjust=c(0, 0.5, 1)))+
  theme_light()+
  theme(
    legend.position = "right",
    # panel.spacing.x = unit(1, "lines"),
    # panel.spacing.y = unit(1, "lines"),
    #panel.border = element_blank(),
    axis.text.x = element_text(hjust = 0.5),
  )
p_cstock_standing_diff_dist01_all_s

ggsave(p_cstock_standing_diff_dist01_all_s, file="plots/manual/p_cstock_standing_absorption_mreactTF_v1.1_s.pdf", width=16*plotscaler, height=9*plotscaler)





# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# # ggplot(data=diffdt_all[subset=="all", mean(cstock_standing_diff), by=.(mgmtreact, dharv, year)], aes(x=year, y=V1, col=as.factor(dharv), linetype=mgmtreact))+
# #   geom_line()+
# #   ylab("Difference in cstock_standing (undisturbed as baseline)")
# # 
# 
# # 
# # diffdt
# # ggplot()+
# #   geom_area(data=diffdt_all[dharv==0.5 & mgmtreact==T & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
# #   geom_area(data=diffdt_all[dharv==0.5 & mgmtreact==T & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)
# 
# 
# # 
# # p_vdiff_dist01_mreactF<- ggplot()+
# #   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
# #   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
# #   facet_wrap(~dharv)+
# #   ggtitle("mgmtreact=FALSE")
# # ggsave(p_vdiff_dist01_mreactF, file="plots/p_vdiff_dist01_mreactF_v0.1.pdf", width=16*0.7, height=9*0.7)
# # p_vdiff_dist01_mreactF<- ggplot()+
# #   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(vdiff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
# #   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(vdiff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
# #   facet_wrap(~dharv)+
# #   ggtitle("mgmtreact=FALSE")
# # p_vdiff_dist01_mreactF
# 
# 
# p_cstock_standing_diff_dist01_mreactF<- ggplot()+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
#   geom_area(data=diffdt_all[mgmtreact==F & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
#   facet_grid(cols=vars(dharv), rows=NULL)+
#   ggtitle("mgmtreact=FALSE")+
#   scale_x_continuous(breaks = c(2000,2050,2100))
# 
# p_cstock_standing_diff_dist01_mreactF
# ggsave(p_cstock_standing_diff_dist01_mreactF, file="plots/manual/p_cstock_standing_diff_dist01_mreactF_v1.pdf", width=16*0.7, height=9*0.7)
# 
# 
# p_cstock_standing_diff_dist01_mreactT<- ggplot()+
#   geom_area(data=diffdt_all[mgmtreact==T & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed"), alpha=0.5)+
#   geom_area(data=diffdt_all[mgmtreact==T & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed"), alpha=0.5)+
#   facet_grid(cols=vars(dharv), rows=NULL)+
#   ggtitle("mgmtreact=TRUE")+
#   scale_x_continuous(breaks = c(2000,2050,2100))
# p_cstock_standing_diff_dist01_mreactT
# 
# ggsave(p_cstock_standing_diff_dist01_mreactT, file="plots/manual/p_cstock_standing_diff_dist01_mreactT_v1.pdf", width=16*0.7, height=9*0.7)
# 
# 
# 
# library(ggpubr)
# p_cstock_standing_diff_dist01_all<- ggarrange(p_cstock_standing_diff_dist01_mreactF, p_cstock_standing_diff_dist01_mreactT, nrow=2, ncol=1, common.legend = T)
# 
# p_cstock_standing_diff_dist01_all
# 
# ggsave(p_cstock_standing_diff_dist01_all, file="plots/manual/p_cstock_standing_diff_dist01_mreactALL_v1.pdf", width=16, height=9)
# 
# 
# #### same, but with dharv 0.5, 0.7, 0.9 only
# diffdt_all[, dharv:=as.factor(dharv)]
# 
# 
# p_cstock_standing_diff_dist01_mreactF_s<- ggplot()+
#   geom_area(data=diffdt_all[dharv%in%c(0.5,0.7,0.9) & mgmtreact==F & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed sites"), alpha=0.5)+
#   geom_area(data=diffdt_all[dharv%in%c(0.5,0.7,0.9) & mgmtreact==F & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed sites"), alpha=0.5)+
#   facet_grid(cols=vars(dharv), rows=NULL)+
#   ggtitle("Management reaction = FALSE")+
#   scale_x_continuous(breaks = c(2000,2050,2100))+
#   geom_hline(yintercept=0)+
#   ylab(bquote( ~Delta ~"Average total C stocks (t C" ~ha^-1 ~")"))+
#   scale_fill_discrete(name="")
# 
# 
# p_cstock_standing_diff_dist01_mreactF_s
# ggsave(p_cstock_standing_diff_dist01_mreactF_s, file="plots/manual/p_cstock_standing_diff_dist01_mreactF_v1_s.pdf", width=16*0.7, height=9*0.7)
# 
# 
# p_cstock_standing_diff_dist01_mreactT_s<- ggplot()+
#   geom_area(data=diffdt_all[dharv%in%c(0.5,0.7,0.9) & mgmtreact==T & subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year, dharv)], aes(x=year, y=V1, fill="undisturbed sites"), alpha=0.5)+
#   geom_area(data=diffdt_all[dharv%in%c(0.5,0.7,0.9) & mgmtreact==T & subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year, dharv)], aes(x=year, y=V1, fill="disturbed sites"), alpha=0.5)+
#   facet_grid(cols=vars(dharv), rows=NULL)+
#   ggtitle("Management reaction = TRUE")+
#   scale_x_continuous(breaks = c(2000,2050,2100))+
#   geom_hline(yintercept=0)+
#   ylab(bquote( ~Delta ~"Average total C stocks (t C" ~ha^-1 ~")"))+
#   scale_fill_discrete(name="")
# p_cstock_standing_diff_dist01_mreactT_s
# 
# ggsave(p_cstock_standing_diff_dist01_mreactT, file="plots/manual/p_cstock_standing_diff_dist01_mreactT_v1_s.pdf", width=16*0.7, height=9*0.7)
# 
# 
# 
# 
# 
# 
# 
# 
# p_cstock_standing_diff_dist01_all_s<- ggplot()+
#   geom_area(data=diffdt_all[subset=="dist_0", mean(cstock_standing_diff)*0.7, by=.(year, dharv, mgmtreact)], aes(x=year, y=V1, fill="undisturbed sites"), alpha=0.5)+
#   geom_area(data=diffdt_all[subset=="dist_all", mean(cstock_standing_diff)*0.3, by=.(year, dharv, mgmtreact)], aes(x=year, y=V1, fill="disturbed sites"), alpha=0.5)+
#   #facet_grid(cols=vars(dharv), rows=vars(mgmtreact), labeller = labeller(dharv = label_value, mgmtreact = label_both))+
#   facet_grid(cols=vars(dharv), rows=vars(mgmtreact), labeller = labeller(dharv = label_value, mgmtreact = label_both))+
#   scale_x_continuous(breaks = c(2000,2050,2100))+
#   geom_hline(yintercept=0)+
#   ylab(bquote( ~Delta ~"Average total C stocks (t C" ~ha^-1 ~")"))+
#   scale_fill_discrete(name="")+
#   theme(axis.text.x = element_text(angle = 315, vjust = 1, hjust=-0.1))
# 
# 
# p_cstock_standing_diff_dist01_all_s
# 
# ggsave(p_cstock_standing_diff_dist01_all_s, file="plots/manual/p_cstock_standing_diff_dist01_mreactTF_v1_s.pdf", width=16*0.7, height=9*0.7)
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# library(ggpubr)
# p_cstock_standing_diff_dist01_all_s<- ggarrange(p_cstock_standing_diff_dist01_mreactF_s, p_cstock_standing_diff_dist01_mreactT_s, nrow=2, ncol=1, common.legend = T)
# 
# p_cstock_standing_diff_dist01_all_s
# 
# ggsave(p_cstock_standing_diff_dist01_all_s, file="plots/manual/p_cstock_standing_diff_dist01_mreactALL_v1_s.pdf", width=16, height=9)
# 
# 
# 
# 
# 
# 
# 
# 
# 
