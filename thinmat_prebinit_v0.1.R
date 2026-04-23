#### THINNING MATRIX FOR STAND INITIATION ####
av_ps<- fread("data/prebin_addvars_ps_v0.1.csv")
av_gf<- fread("data/prebin_addvars_gapf_v0.1.csv")

nsites_ps<- length(unique(av_ps$id))
nsites_gf<- length(unique(av_gf$id))

nSites <- nsites_ps+nsites_gf
maxNlayers <- 6

# include 9 slots for 'thinnings'; 3 for stand initiation (one cohort x 3 spec), 6 for disturbance (2 cohorts x 3 specs )

# ATTENTION: thinmat[,,2] changed from siteID to species (11/23)!!!!!!
thinmat <- array(0, dim=c(nSites, 9, 11), dimnames = list(site=c(1:nSites), thinningnum=c(1:9), vars=c("yos", "species", "layer", "h", "dbh", "ba", "hc", "fractionswitch", "dens_postthin", "Ac", "pHarvTrees"))
)

thinmat[,,c("dens_postthin", "Ac")]  <- NA

# help for thinning matrix:
# A matrix with thinnig inputs. Rows correspond to a thinning event. Column 1 year from the start of the simulation; column 2 is siteID; column 3 layer where thinnings are carried out; column 4 to 7 stand variables (H, D, B, Hc); column 8 parameter that indicates if the stand variables (column 4:7) are provided as fraction of the actual model outputs (value=1 means that fraction is used); column 9 is the stand density after thinning if its value is not -999; colum 10 is Sapwood area of average tree at crown base (m2) if its value is not -999 (see examples).


# needs to be filled with gapfilled dataset only, as those are the only ones with seedling stands to be initiated via thinning matrix
for(siteX in 1:nsites_gf){
  #pin_f[id==10022, ]
#  siteX <- 18 # 18: one full cohort of devclass 2
#  siteX <- 22 # 22: dclass2 spruce & pine below pine shelter
 
  
  siteX2 <- siteX+nsites_ps
  siteXid <- siteX2
  
  # siteX2 <- siteXid <- 1722
  # thinmat[siteX2,,"siteID"] <- siteXid UPDATE: changed to represent species in package!


  # from prebas' parameters.r file:
  ###default initial state at plantation
  #  initSeedling.def <- c(1.31,0.5,0.0431969,0.2,NA)
  # names(initSeedling.def) <- c("H","dbh","BA","hc","Ac")


  if(av_gf[id==siteXid, any(devclass==2, na.rm=T)]){
    ##### ATTENTION!!! ###
    # species need to be introduced in multiinitvar
    #pin_f[id==siteXid & devclass==2, spec]
    # using specshare to not initiate layers that are empty
    # thinmat[siteX2,1:3,"yos"] <- av_gf[id==siteXid & devclass==2, ifelse(specshare>0, yrs_til_bh, 0)]
    # thinmat[siteX2,1:3,"layer"] <- av_gf[id==siteXid & devclass==2, layer] * av_gf[id==siteXid & devclass==2, specshare>0] # could be either 1:3 or 4:6
    # thinmat[siteX2,1:3,"h"] <- 1.31 * av_gf[id==siteXid & devclass==2, specshare>0]
    # thinmat[siteX2,1:3,"dbh"] <- 0.5 * av_gf[id==siteXid & devclass==2, specshare>0]
    # thinmat[siteX2,1:3,"ba"] <- 0.0431969 * av_gf[id==siteXid & devclass==2, specshare]
    # thinmat[siteX2,1:3,"hc"] <- 0.2 * av_gf[id==siteXid & devclass==2, specshare>0]
    # 
    #siteXid <- 2607
  # UPDATE 27/11/23: now using ba directly  
    thinmat[siteX2,1:3,"yos"] <- av_gf[id==siteXid & devclass==2, ifelse(ba>0, max(yrs_til_bh,1), 0)] # in gapf input: yrs till bh = 0 possible, thinmat not active in yos 0...
    thinmat[siteX2,1:3,"layer"] <- av_gf[id==siteXid & devclass==2, layer] * av_gf[id==siteXid & devclass==2, ba>0] # could be either 1:3 or 4:6
    thinmat[siteX2,1:3,"h"] <- 1.31 * av_gf[id==siteXid & devclass==2, ba>0]
    thinmat[siteX2,1:3,"dbh"] <- 0.5 * av_gf[id==siteXid & devclass==2, ba>0]
    thinmat[siteX2,1:3,"ba"] <- av_gf[id==siteXid & devclass==2, ba]#0.0431969 * av_gf[id==siteXid & devclass==2, specshare]
    thinmat[siteX2,1:3,"hc"] <- 0.2 * av_gf[id==siteXid & devclass==2, specshare>0]
    thinmat[siteX2,1:3,"species"] <- av_gf[id==siteXid & devclass==2, spec]
    
    

    
  }
  # thinmat[siteX2,,]
  # av_gf[id==1699, ]

  # thinmat[siteX2,,] 
  # 
  # 
  # 
  # 
  # 
  # 
  # thinmat[siteX2,1:3,"hc"] 
  # 
  # 
  # 
  # av_gf[devclass==2, unique(id)]
  # 
  # siteXid <- siteX2 <- 1722
  # av_gf[id==siteXid, ]
  # thinmat[siteX2,,] 
  # 
  
  
  
  
  
    # 
  
  
  if(av_gf[id==siteXid, any(devclass==1, na.rm=T)]){
    ##### ATTENTION!!! ###
    # species need to be introduced in multiinitvar
    # UPDATE 11/23: can be introduced via thinmat in place of siteID [,,2]
    #av_gf[id==siteXid & devclass==2, spec]

    # unstocked, so no need to consider any other layers
    # initiate as monocultures, so all in layer 1
    thinmat[siteX2,1,"yos"] <- av_gf[id==siteXid, mean(preb_initage)]
    thinmat[siteX2,1,"species"] <- av_gf[id==siteXid & layer==1, spec] #UPDATE 11/23
    thinmat[siteX2,1,"layer"] <- 1
    thinmat[siteX2,1,"h"] <- 1.31
    thinmat[siteX2,1,"dbh"] <- 0.5
    thinmat[siteX2,1,"ba"] <- 0.0431969
    thinmat[siteX2,1,"hc"] <- 0.2
  }
  print(paste("Site", siteX, "done"))
}

# 
# av_gf[id==1691 & layer==1, spec]
# 
# av_gf[devclass==1, unique(id)]
# av_gf[id==1691,]
# 
# thinmat[1691,,]
# 
# d2ids<- av_gf[devclass==2, unique(id)]
# thinmat[d2ids,1:3,2] #spec
# thinmat[d2ids,1:3,6] #ba
# 
# 
# av_gf[id==2603,,]
# 
# thinmat[,,]
# thinmat[2000,,]
# av_gf[devclass==3,]
# 
# av_gf[devclass==2, unique(id)]
# av_gf[id==1784,]
# thinmat[1784,,]
# 
# av_gf[devclass==3, yrs_til_bh]
# av_gf[devclass==2, yrs_til_bh]
# 
# av_gf[, table(yrs_til_bh, useNA = "ifany")]
# 
# 
# 
# 
# ### !!! years tilll bh NAs
# 
# 
# thinmat[6,,]
# # ..checking
# thinmat[1681+18,,]
# thinmat[1681+22,,]
# thinmat[1681+26,,]
# 
# av_gf[devclass==2, id]


# ..seems ok!

thinmat[1781,,]

save(thinmat, file="data/thinningmat_toinit_v0.1.Rdata")
