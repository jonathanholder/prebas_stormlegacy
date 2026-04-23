# GAPFILLING LOOP
# variability in gapfilling procedure due to sampling disturbance occurence T/F
# --> run multiple times, then use mean/median run (based on total killed v)
library(data.table)
library(ggplot2)
source("r/nfi9_gapfilling.pstorm_v1.2_loop.preproc.R")

## run gapfilling 100 times

nruns <- 100
for(runX in c(1:nruns)){
  st <- Sys.time()
  print(paste0("Starting run ", runX, ", pre-processing done"))
  print("Pre-processing done")
  source("r/nfi9_gapfilling.pstorm_v1.2_loop.R")
  fwrite(n9, paste0("data/gapfillingloop/n9/n9_gapfilled_run", runX, "_", round(tot_vkilled), ".csv"))
  print(paste0("Run ", runX, " done, time elapsed: ", round(Sys.time()-st)))
}


# combine results 
for(runX in c(1:100)){
  #runX <- 1
  gapfX <- fread(paste0("data/gapfillingloop/summaries/gapfilling_resoverview_out", runX, ".csv"))
  gapfX[, run:=runX]
  if (runX==1){
    gapf_all <- gapfX
  }
  else{
    gapf_all <- rbind(gapf_all, gapfX)
  }
}

fwrite()



gapf_all[, vkilled_abs:=gapf_vkilled_mean*gapf_n_dist]
vkilled_total<- gapf_all[, sum(vkilled_abs), by=run]
vkilled_total
ggplot(data=vkilled_total, aes(x=V1))+
  geom_histogram(binwidth=10)+
  xlab("killed vol (m3)")
meanvkilled<- mean(vkilled_total$V1)
meanvkilled
median(vkilled_total$V1)

vkilled_total[, absdev:=abs(V1-meanvkilled) ]
vkilled_total[order(absdev),]
