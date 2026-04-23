.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
# plotting and summary functions
source("r/functions.R")

#### SETTINGS ####

#pout_dist0_pharv0_mgmt.reg.none1-3_cc.cutarea2_run20.Rdata
# use run for site number
#runs <- 1:2 # runs, integer vector; need to be present in both scenarios
#runs <- c(2,4,5,7:9)
# scen1
# scen1name <- "dist"
# distx1 <- 1 # disturbance switch 0/1
# pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"


# 
# addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _

varx <- "v.vrem"

addinf1 <-  "_salvlog2_dx1.5_thresh10"
# 
# addinf2 <- addinf1
# addinf3 <- addinf1

addinf2 <- "salvlog_v0.ibfra" #leave empty "" or use leading _
addinf3 <- "_nomgmt.v0.ibfra" #leave empty "" or use leading _
addinfx <- "_xx"



av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")
av_gf[, vkilled_tot:=max(vkilled_tot), by=id]

all <- c(av_gf[, unique(id)], av_ps[,unique(id)])
dist_0<- c(av_gf[vkilled_tot==0, unique(id)], av_ps[V_killedstorm==0, unique(id)])
dist_all<- c(av_gf[vkilled_tot>0, unique(id)], av_ps[V_killedstorm>0, unique(id)])
#dist5<- c(av_gf[vkilled_tot>0 & vkilled_tot<=5, unique(id)], av_ps[V_killedstorm>0 & V_killedstorm<=5, unique(id)])
dist_low<- c(av_gf[vkilled_tot>0 & vkilled_tot<10, unique(id)], av_ps[V_killedstorm>0 & V_killedstorm<=10, unique(id)])
dist_high<- c(av_gf[vkilled_tot>=10, unique(id)], av_ps[V_killedstorm>=10 , unique(id)])
# dist20plus<- c(av_gf[vkilled_tot>20, unique(id)], av_ps[V_killedstorm>20, unique(id)])









subsets <- c("all", "dist_0", "dist_all", "dist_low", "dist_high")







#for(subsetx in subsets){}
subsetx="all"
load(paste0("plots/plotobjs_", addinf1, "_", subsetx, ".Rdata"))
diffdt_1 <- diffdt
# p_dv1<- p_dv
# p_dvrem1<- p_dvrem
load(paste0("plots/plotobjs_", addinf2, "_", subsetx, ".Rdata"))
diffdt_2 <- diffdt
# p_dv2<- p_dv
# p_dvrem2<- p_dvrem
load(paste0("plots/plotobjs_", addinf3, "_", subsetx, ".Rdata"))
diffdt_3 <- diffdt
# 
# p_dv3<- p_dv
# p_dvrem3<- p_dvrem
######


diffdtx1 <- diffdt_1[subset==paste(subsetx), ]
diffdtx2 <- diffdt_2[subset==paste(subsetx), ]
diffdtx3 <- diffdt_3[subset==paste(subsetx), ]
nx <-  length(eval(parse(text =subsetx)))



 max<- data.table(m1=diffdt_1[, max(v), by=subset]$V1, m2=diffdt_2[, max(v), by=subset]$V1, m3=diffdt_3[, max(v), by=subset]$V1)
 max[,max:=pmax(m1,m2,m3)]
 min<- data.table(m1=diffdt_1[, min(v), by=subset]$V1, m2=diffdt_2[, min(v), by=subset]$V1, m3=diffdt_3[, min(v), by=subset]$V1)
 min[,min:=pmin(m1,m2,m3)]
 min
 minmax <- data.table(subset=subsets, min=min$min, max=max$max)
 minmax_remv <- minmax
 minmax_remv$min <- c(-1,-4, -3, -5.5, -25)
   minmax_remv$max <- c(1,1.2, 9, 2.2, 100)
   for(subsetx in (subsets)){

     subsets <- c("all", "dist_0", "dist_all", "dist_low", "dist_high")
     
     if(subsetx=="all") subsetx_title <- "All plots"
     if(subsetx=="dist_0") subsetx_title <- "Undisturbed plots"
     if(subsetx=="dist_all") subsetx_title <- "All disturbed plots"
     if(subsetx=="dist_low") subsetx_title <- "Disturbed plots: low disturbance intensity"
     if(subsetx=="dist_high") subsetx_title <- "Disturbed plots: high disturbance intensity"

     
     
     
     
  ymin <- minmax[subset==subsetx, min]  
  ymax <- minmax[subset==subsetx, max]  
  
  yminremv <- minmax_remv[subset==subsetx, min]  
  ymaxremv <- minmax_remv[subset==subsetx, max]  
  
  
  
    diffdtx1 <- diffdt_1[subset==paste(subsetx), ]
    diffdtx2 <- diffdt_2[subset==paste(subsetx), ]
    diffdtx3 <- diffdt_3[subset==paste(subsetx), ]
    nx <-  length(eval(parse(text =subsetx)))
    
      #eval(parse(text =subsetx))
      p_dv1<- ggplot()+
          geom_line(data=diffdtx1, aes(x=year, y=v, col=as.factor(run)), alpha=0.4)+
          geom_smooth(data=diffdtx1[year>2000], aes(x=year, y=v), col="black")+ 
        geom_hline(yintercept=0, col="red", lty=2, size=0.8)+
        ggtitle("No salvage logging, BAU")+
          ylim(ymin, ymax)+
          scale_x_continuous(breaks = seq(2000, 2100, by = 20))+
        theme(legend.position = "none", plot.title = element_text(size=14, face="bold", hjust=0.5))+
        #ylab(('Difference in growing stock '(m^3 ha^-1)))
      ylab(bquote('Difference in growing stock  ('*m^3~ha^-1*')'))
      p_dv1

      expression("My Main Title"["No. 2"] ~ alpha ^ beta)
      
        p_dvrem1<- ggplot()+
            geom_line(data=diffdtx1, aes(x=year, y=vrem, group=as.factor(run)), alpha=0.4, col="grey")+
            geom_smooth(data=diffdtx1[year>2000], aes(x=year, y=vrem), col="black")+ 
          geom_hline(yintercept=0, col="red", lty=2, size=0.8)+
          # ylim(-0.2,0.2)+ 
          ylim(yminremv, ymaxremv)+
          
            scale_x_continuous(breaks = seq(2000, 2100, by = 20)) +
            theme(legend.position = "none")+
          ylab(bquote('Difference in annual harvests ('*m^3~ha^-1~a^-1*')'))
        
        #ggtitle("mean harvested roundwood volume (m3/ha/a)")+
          #geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3)))
          # annotate("label", x = 2070, y = 0.8*max(diffdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3))) 
          #eval(parse(text =subsetx))
          
          
          
          p_dv2<- ggplot()+
              geom_line(data=diffdtx2, aes(x=year, y=v, col=as.factor(run)), alpha=0.4)+
              geom_smooth(data=diffdtx2[year>=2003], aes(x=year, y=v), col="black")+ 
            geom_hline(yintercept=0, col="red", lty=2, size=0.8)+
            ggtitle("Salvage logging, BAU")+         
            theme(legend.position = "none", plot.title = element_text(size=14, face="bold", hjust=0.5))+
            
             ylim(ymin, ymax)+
              scale_x_continuous(breaks = seq(2000, 2100, by = 20)) +
              theme(legend.position = "none")+
            ylab(" ")
          
            p_dvrem2<- ggplot()+
              geom_line(data=diffdtx2, aes(x=year, y=vrem, group=as.factor(run)), alpha=0.4, col="grey")+
              geom_smooth(data=diffdtx2[year>=2003], aes(x=year, y=vrem), col="black")+ 
              geom_hline(yintercept=0, col="red", lty=2, size=0.8)+
              ylim(yminremv, ymaxremv)+
              scale_x_continuous(breaks = seq(2000, 2100, by = 20)) +
                theme(legend.position = "none")+
              ylab(" ")
            
            #ggtitle("mean harvested roundwood volume (m3/ha/a)")+
              #geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3)))
              # annotate("label", x = 2070, y = 0.8*max(diffdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3))) 
              
              
              p_dv3<- ggplot()+
                  geom_line(data=diffdtx3, aes(x=year, y=v, col=as.factor(run)), alpha=0.4)+
                  geom_smooth(data=diffdtx3[year>2000], aes(x=year, y=v), col="black")+ 
                  geom_hline(yintercept=0, col="red", lty=2, size=0.8)+
                  ggtitle("No management")+
                theme(legend.position = "none", plot.title = element_text(size=14, face="bold", hjust=0.5))+
                
                 ylim(ymin, ymax)+
                  scale_x_continuous(breaks = seq(2000, 2100, by = 20)) +
                  theme(legend.position = "none")+
                ylab(" ")
              
              
                p_dvrem3<- ggplot()+
                  geom_line(data=diffdtx3, aes(x=year, y=vrem, group=as.factor(run)), alpha=0.4, col="grey")+
                  geom_smooth(data=diffdtx3[year>2000], aes(x=year, y=vrem), col="black")+ 
                    geom_hline(yintercept=0, col="red", lty=3)+
                 ylim(yminremv, ymaxremv)+
                  scale_x_continuous(breaks = seq(2000, 2100, by = 20)) +
                    theme(legend.position = "none")+
                  ylab(" ")
                
                #ggtitle("mean harvested roundwood volume (m3/ha/a)")+
                  #geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3)))
                  # annotate("label", x = 2070, y = 0.8*max(diffdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3))) 
                  
                  
                  
                  
                  
                  
                  
                  p_dall<- ggarrange(p_dv1, p_dv2, p_dv3, p_dvrem1, p_dvrem2, ncol=3, nrow=2, common.legend = F)
                  #p_dall<- annotate_figure(p_dall, top =paste0("Difference between scenarios \nbaseline: ", scen2name, ", deviating scenario: ", scen1name))
                 # p_dall<- annotate_figure(p_dall, top =paste0("Difference in growing stock, disturbance vs no disturbance"))
                  p_dall<- annotate_figure(p_dall, top =text_grob(paste0("[N = ", nx, " / ", round(nx/2616*100, 1), "%]\n"), color = "darkgrey", size = 14))
                  p_dall<- annotate_figure(p_dall, top =text_grob(paste0(subsetx_title), color = "black", size = 22, face="bold"))
                  # ggsave(p_dall, file=paste0("plots/scendiff_nod.v.d_", subsetx, addinf1,addinfx,".pdf"), width=16, height=9)
                      # 
                      # 
                      # 
                      # p_dall<- annotate_figure(p_dall, top =paste0("Difference between scenarios \nbaseline: ", scen2name, ", deviating scenario: ", scen1name))
                      # p_dall<- annotate_figure(p_dall, top =text_grob(paste0(subsetx, " \n[N=", nx, "/", round(nx/2616*100, 1), "%]"), color = "darkred", size = 14))
                      # 
                      # 
                      # 
                      
                      
                      
                      ggsave(p_dall, file=paste0("plots/scendiff_nod.vs.d_", varx, "_", subsetx, addinfx,".pdf"), width=16, height=9)
                    
                      }

 library(qpdf)
 plotfiles <- list()
 for(subsetx in subsets){
   plotfiles <- append(plotfiles, paste0("plots/scendiff_nod.vs.d_", varx, "_", subsetx, addinfx,".pdf"))
 }
 subsetx <- "ALL"
 pdf_combine(plotfiles, paste0("plots/scendiff_nod.vs.d", subsetx, addinfx,"_v0.1.pdf"))
 
 
