## Mikko Peltoniemi 25.1.2023
## Resonate case study in Kokemäenjoki region
## Inputs: NFI 9 (permanent plots)
##         Storm-NFI immediately after the storms in 2001
## Note: Storm inventory and methods are documented here: https://doi.org/10.14214/ma.6803 
##       Some clusters from NFI 9 have been omitted from storm inventory
##       because damage were not expected (one or no mature forests)
##       In storm inventory, no of killed trees, volume lost, severity and BA 
##       right before storm were assessed.



library(sf)
library("rnaturalearth")
library("rnaturalearthdata")
library(ggplot2)
library(ggthemes)
library(ggspatial)
library(data.table)
library(tidyr)
library(cowplot)
library(Rprebasso)
library(randomForest)
fin <- ne_countries(scale = "medium", country="finland", returnclass = "sf")
load('/Users/mikkopeltoniemi/Library/CloudStorage/OneDrive-Valtion/Active/Projektit/RESONATE/CaseStudy/2001-myrskyt/mdata_2017_09_15.Rdata')
mdata = data.table(mdata)
mdata[, x:=vmi11_kaX - 3e6]
mdata[, y:=vmi11_kaY]
mdata[, m_tuhoaste:=ifelse(is.na(m_tuhoaste), 0, m_tuhoaste)]
m = st_as_sf(mdata, coords = c('x', 'y'))
st_crs(m) = 3067
st_transform(m, 4326) # wgs84

## Read in NFI9 data
jaksot = fread('/Users/mikkopeltoniemi/Library/CloudStorage/OneDrive-Valtion/Active/Projektit/RESONATE/CaseStudy/vmi9/jaksot9.csv')
kuv = fread('/Users/mikkopeltoniemi/Library/CloudStorage/OneDrive-Valtion/Active/Projektit/RESONATE/CaseStudy//vmi9/vmi9_kuv.dat')
colnames(kuv) = paste("kuv", "_", colnames(kuv), sep="")

bounds <- st_read("/Volumes/DFS2/Groups/Paikkatieto/120_Hallintorajat/Suomen ulkorajat/suomi.shp")
#"data/NEON-DS-Site-Layout-Files/HARV/HarClip_UTMZ18.shp")
test = st_read('/Users/mikkopeltoniemi/Downloads/Ranskalankorpi-kasittelyt.shp')
koke <- st_read("/Users/mikkopeltoniemi/Library/CloudStorage/OneDrive-Valtion/Active/Projektit/RESONATE/CaseStudy/focusarea-disturbance-kokemaenjoki/koke.shp")
koke = st_simplify(koke, preserveTopology = FALSE, dTolerance = 1000)
urj = st_read('/Users/mikkopeltoniemi/Library/CloudStorage/OneDrive-Valtion/Active/Projektit/RESONATE/CaseStudy/urjala_outline/urjala_outline.shp')

## ------------
## Storm history to depict the significance of Janika/Pyry
storms = data.table(loss = c(0.1, 0.105, 1, 0.14, 1, 0.45, 1.5, 0.3, 3.5, 7.3, 4, 3, 2.5,
                        0.1, 0.4, 8.1, 1, 0.5, 0.75, 1),
year=c(2019, 2016, 2015, 2015, 2013, 2013, 2013, 2012, 2011, 2001, 1985, 1982, 1978,
    2017, 2014, 2010, 2002, 1985, 1972, 1961),
type=c(rep("Windstorm", 13), rep("Thunderstorm", 7)))

p0 = ggplot(storms, aes(fill=type, y=loss, x=year)) +
    geom_bar(position='dodge', stat='identity') + ylab('Wood volume loss, mill. m3') + xlab('Year')

p0
## -----------

## Storm damage data:
## In dataset mdata obtained from Susanne, the following codings are used
## tuho_tuuli: presence of wind damage in previous inventory
## tuhoaste: damage degree
## m_tuhoaste: contains information about mild (value = 0) and absent damage grouped to
##             category 0  (probably overwritten of NAs by accident)
## m_tuhoaste01 has been created from m_tuhoaste, and it seems it was before overwriting NA

## CREATE A NEW VARIABLE WHICH SEPARATES MILD ONES, assigning -1 to plots where no damage exists
mdata[, m_damageseverity:=m_tuhoaste + m_tuhoaste01 -1]
## m_rulu: number of damage stems per ha
## m_ktil: mean volume per ha (orig NFI document says 0.1 m3/ha, but not sure about it here)

p = 
    ggplot()  + 
    geom_sf(data=bounds) +
    geom_sf(data=koke, fill = "navy", alpha = 0.1) + 
    geom_sf(data = urj, alpha=0.2, fill="yellow") +
    xlab("Longitude") + ylab("Latitude") +
    coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
    annotation_scale(location = "br", width_hint = 0.5) +
    geom_point(data=mdata, aes(x=jitter(x, 200), y=jitter(y, 200),
                   col=factor(tuho_tuuli > 0), alpha=0.2 )) 
p2 = ggplot()  + 
    geom_sf(data=bounds) + 
    geom_sf(data=koke, fill = "navy", alpha = 0.1) + 
    geom_sf(data = urj, alpha=0.2, fill="yellow") +
    xlab("Longitude") + ylab("Latitude") +
    coord_sf(crs = st_crs(3067), xlim = c(190000, 500000), ylim = c(6600000, 7100000) ) +
    annotation_scale(location = "br", width_hint = 0.5) +
    geom_point(data=mdata, aes(x=jitter(x,200), y=jitter(y, 200),
                   col=factor(m_damageseverity >=0), alpha=0.2 )) 

p3a = ggplot(mdata, aes(m_damageseverity) ) + 
    geom_histogram() + xlab("Severity") + ylab("N plots")
p3b = ggplot(mdata, aes(x=factor(m_damageseverity), y=m_rulu)) + 
  geom_boxplot(outlier.colour="red", outlier.shape=8) + xlab("Severity") + ylab("N trees")
p3 = plot_grid(p3a, p3b)
p3



## START PROCESSING OUTPUT FILES FOR JONATHAN -------------------
## Merge inventory data to storm data:

dt = mdata[, .(lohkoY, lohkoX, ka, lomu, vmi9_vuosi, x, y,
          tuho01_pre, tuho_aika, tuho_tuuli, 
          maalaji, kasvuptyyp, kuvppa, lask_rl, keskipit_arvio, suo, ## (Totals)
          ppa_paiv, ## Updated BA after harvest (can be also damage induced)
          khlk1, keskilapimit, metsikonika,
          puulaji1, puulaji1_osuus, sivulaji1, sivulaji1_osuus, keskipit1,
          khlk2, puulaji2, keskipit2, keskilapimit2, sivupuulaji2, 
          lask_rl, m_rulu, m_ktil)]


dt2 = merge(mdata[, .(kuv_lohx=lohkoX, kuv_lohy=lohkoY, 
                      kuv_koeala=ka, kuv_lohmuo=lomu,
     khlk1, khlk2, suo, x, y, 
     ## m_rulu = no. of damage trees, m_ktil=tot vol damage trees (0.1 m3),
    #m_ctopi=management need, m_tuhoaste=damage class:
     m_rulu, m_ktil, m_ctopi, m_tuhoaste, 
    ## PREV INV:
    tuho01_pre,tuho_syy_class, tuho_tuuli, tuho_ilmiasu_class,
     ## kuvppa: Orig vmi9 BA, tuhoinventoinnissa arvioi, m_ppa:BA mahd tehtyjen hakk. jälk ei siis tuhon seurauksena, 
     ## m_ppa_paiv: edellinen jos tuhoinv oli NA niin tässä orig vmi9 kuvppa, 
     kuvppa, m_ppa, m_ppa_paiv = ppa_paiv, 
     m_thak, m_hak_aika = hak_aika, # hakk aikaa ei arvioitu kunnolla tuhoinventoinnissa
     m_keskilapimit = keskilapimit, m_keskipitarvio = keskipit_arvio 
    )], 
    kuv[kuv_kuvio==1], all.x=TRUE)


## -------------------------------------------------------------------------
## The following creates three species-two canopy layers dataset for the inventory plots.
## Note that side-species (sivplaji) get same dimensions as the dominant three, 
## and that only two canopy layers existed. BA of side species can be estimated
## from species proportions, see below

dt2[, kuv_j2ppa:=as.double(kuv_j2ppa)] # some type problems
dt2[, kuvppa:=as.double(kuvppa)]
out = dt2[, .(x=rep(x, 6), y=rep(y, 6),
    SiteID=rep(paste(x, y), 6),
    pvm = rep(kuv_pvm, 6),
    suo=rep(suo, 6),
    kuv_maaluo=rep(kuv_maaluo, 6),
    kuv_kaspai=rep(kuv_kaspai, 6),
    kuv_paatyy=rep(kuv_paatyy, 6),
    Layer=1:6,
    Age=c(rep(kuv_d13ika+kuv_ikalis, 3), rep(kuv_j2d13ika + kuv_j2ikalis, 3)),
    Species=c(kuv_paaplaji, kuv_sivplaji1, kuv_sivplaji2,
        kuv_j2paaplaji, kuv_j2sivplaji1, kuv_j2sivplaji2),
    H = as.double(c(kuv_keskipit, kuv_keskipit, kuv_keskipit,
        kuv_j2keskipit, kuv_j2keskipit, kuv_j2keskipit)),
    D = as.double(c(kuv_keskilpm, kuv_keskilpm, kuv_keskilpm, 
        kuv_j2keskilpm, kuv_j2keskilpm, kuv_j2keskilpm)),
    PROP = c(kuv_paaplajios/10, kuv_sivplaji1os/10, (10-kuv_sivplaji1os-kuv_paaplajios)/10, # From volume
             kuv_j2paaplajios/10, kuv_j2sivplaji1os/10, (10-kuv_j2paaplajios-kuv_j2sivplaji1os)/10),
    PPA = c(rep(kuvppa-ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3), 
            rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory
    PPA_updated_wharvest = c(rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3), rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3))*
      rep(ifelse(m_ppa_paiv/kuvppa < 1, m_ppa_paiv/kuvppa, 1), 6), # updated total stand BA after possible harvests
    kuv_kuvppa = rep(kuvppa, 6),
    kuv_j2ppa = rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 6),
    N = c(rep(kuv_rlkok-ifelse(is.na(kuv_j2rlkok), 0, kuv_j2rlkok), 3), # to be update later, see below
          rep(ifelse(is.na(kuv_j2rlkok), 0, kuv_j2rlkok), 3))*10000/50, ## Vain kehluo 2 ja 3, 50 m2 alalta
    N_killedstorm = rep(m_rulu, 6), # Dead in 2001 inventory, replicated here for all classes
    V_killedstorm = rep(ifelse(is.na(m_ktil),0, m_ktil), 6), # dead in 2001 inventory, -"-, units 0.1 m3
    KHLK = c(rep(kuv_kehluo, 3),
        rep(kuv_j2kehluo, 3)),
    JAKLKM = rep(kuv_jaklkm, 6),
    JAKASE = c(rep(kuv_jakasema, 3), rep(kuv_j2asema, 3)),
    JAKNO = 1:6,
    Hc = rep(NA,  6), 
    Storm_inv_severity=m_tuhoaste, 
    management_suggestion_ctopi = m_ctopi,
    damage_pre = tuho01_pre, damage_reason_pre = tuho_syy_class, 
    wind_damage_pre = tuho_tuuli, damage_class_pre = tuho_ilmiasu_class,
    kuv_tuhilm1, kuv_tuhsyn1, kuv_tuhaih1, kuv_tuhaste), 
    by=.(kuv_lohmuo, kuv_lohy, kuv_lohx, kuv_koeala)]

    
## Then, estimate layer-specific BA and N if data allows, see later for exceptions
out[, BA:=PROP*PPA]
out[(is.na(BA) | BA == 0) & !is.na(Species), N:=PROP*PPA]


## Note that there are many exceptions in NFI data. E.g. 
## Here's code for assigning tree species for clear-cuts, but
## no clearcuts KHLK == 1 were in this subset, as they are generally few
out[KHLK == 1 & kuv_kaspai == 1 & JAKASE == 1, Species:=2]
out[KHLK == 1 & kuv_kaspai == 2 & JAKASE == 1, Species:=2]
out[KHLK == 1 & kuv_kaspai == 3 & JAKASE == 1, Species:=sample(c(1,2,3), .N, prob=c(0.51, 0.42, 0.07))]
out[KHLK == 1 & kuv_kaspai > 3 & JAKASE == 1, Species:=sample(c(1,2, 3), .N, prob=c(0.95, 0.02, 0.03))]

## Set prebas defaults for seedlings dev class H < 1.3 m, but only for dominant (vallitseva), monoculture. 
out[KHLK == 2 & is.na(D) & !is.na(Species) & JAKASE == 1, D:=0.5] # Set to prebas defaults to seedling forest if still missing
out[KHLK == 2 & !is.na(D) & !is.na(Species) & JAKASE == 1, H:=1.5] ## H originally ranges from 1 to 12 m, why? it is inconsistent with D=0.5
out[KHLK == 2 & !is.na(D) & !is.na(Species) & JAKASE == 1, BA:=N*(D/100/2)^2*pi]
#out[KHLK == 2 & is.na(D) & !is.na(Species)& JAKASE == 1, B_beforestorm:=0.04311969]
out[KHLK == 2 & !is.na(D) & !is.na(Species) & JAKASE %in% 2:3, D:=0] ## Zero out other species
out[KHLK == 2 & !is.na(D) & !is.na(Species) & JAKASE %in% 2:3, BA:=0] ## Zero out other species
out[KHLK == 2 & !is.na(D) & !is.na(Species) & JAKASE %in% 2:3, N:=0] ## Zero out other species


## D often missing or inconsistent with development class information in younger dev. classes <= 3
## Fix D if there is something using development class-based assumptions
out[KHLK == 3 & !is.na(Species), D:=runif(.N, 1.31, 8)] # D should be in this interval for dev class 3
out[(is.na(BA) | BA == 0) & KHLK == 3 & !is.na(Species) & !is.na(N), 
    BA:=N*(D/2/100)^2*pi] ## Use N and D to estimate B if they exist
out[(is.na(N) | N == 0) & KHLK == 3 & !is.na(Species) & !is.na(BA), 
    N:=BA/((D/2/100)^2*pi)] ## Use N and D to estimate B if they exist


## Fin / clean
out[Species == 0 | is.na(Species), N:=0]
out[Species == 0 | is.na(Species), H:=0]
out[Species == 0 | is.na(Species), D:=0]
out[Species == 0 | is.na(Species), BA:=0]
out[PROP == 0 | is.na(PROP), N:=0]
out[PROP == 0 | is.na(PROP), H:=0]
out[PROP == 0 | is.na(PROP), D:=0]
out[PROP == 0 | is.na(PROP), BA:=0]

## If after these steps there is a possibility to estimate N or BA based on BA or NA, do it:
out[(is.na(N) | N == 0) & BA > 0, N:=BA/((D/2/100)^2*pi)] ## Estim N based PPA props if it exists
out[(is.na(BA) | BA==0)  & N > 0, BA:=N*(D/2/100)^2*pi] ## Use N and D to estimate B if they exist
out[(is.na(BA) | BA == 0) & (is.na(N) | N == 0),  BA:=0] # clean
out[(is.na(BA) | BA == 0) & (is.na(N) | N == 0),  N:=0] # clean

## Simplify species
out[Species %in% c(3:10, paste("B", 0:9, sep="")), Species:=3]
out[Species %in% c("A1", "A2", "A3", "A8"), Species:=1]
out[Species %in% c("A4", "A5", "A6", "A7", "A9", "A0"), Species:=2]


## Heights are problematic...exist only for small dev classes. 
## better to use predicted values based on D

## Use RF model I created earlier, FALSE: load it (TRUE: or redo it from tree data)
## Create model for heigth based on other data (VMI12) ---------------------
## Takes some time to run, change to TRUE if you repeat the fit
if (FALSE) {
  load("/Volumes/groups/Metsätuho/VMI/valmis_vmi/20220228/vmi9-13_puu_kuvio_20220228_v02.RData")
  # --> "vmi" "vmi11.kuv.os" "vmi12.kuv.os" "vmi13.kuv.os"
  vmi = data.table(vmi)
  vmi = vmi[!is.na(pituus)]
  ## Create height models based on subset of nfi tree data.
  vmi2 = vmi[pkoo < 7100000 & vmi < 11, .(H=pituus/10, kuv_kuvppa=kuvppa, Species =puulaji,
                                          kuv_maaluo = maaluo, kuv_paatyy = paatyyppi, kuv_kaspai = kaspaityy,
                                          D = d13/10, y= pkoo )]
  vmi2 = na.omit(vmi2)
  pit.rf = randomForest(H ~ D + log(D+1) + kuv_maaluo + kuv_paatyy +
                          kuv_kaspai + y + kuv_kuvppa + Species, data = vmi2)
  #save(pit.rf, file="height.model.rf.RData")
  importance(pit.rf)
  preds = predict(pit.rf, newdata=vmi2, type="response")
  plot(preds[seq(1, 98000, 50)], vmi2[seq(1, 98000, 50), H])
  abline(a=0, b=1)
  
} else {
  load('height.model.rf.RData')
}
## Predict heigths with RF
preds = predict(pit.rf, newdata=out, type="response")
plot(out$D, preds, col=factor(out$Species))
out[, Hpredicted_rf:=preds]
out[Layer == 1, plot(out$H, preds, col=factor(out$Species))]

## RF model overestimates at zero, return to prebas defaults
plot(out$D, out$Hpredicted_rf, col=factor(out$Species), xlim=c(0,4), ylim=c(0,7))
out[D<0.5, Hpredicted_rf:=1.5]
plot(out$D, out$Hpredicted_rf, col=factor(out$Species), xlim=c(0,4), ylim=c(0,7))
out[D == 0, Hpredicted_rf:=0]


## Estim volume with Laasasenaho 1982
out[Species == 1, V_Laasasenaho1982:=N*0.036089 * D^2.01395 * (0.99676)^D * Hpredicted_rf^2.07025 * (Hpredicted_rf-1.3)^(-1.07209)]
out[Species == 2, V_Laasasenaho1982:=N*0.022927 * D^1.91505 * (0.99146)^D * Hpredicted_rf^2.82541 * (Hpredicted_rf-1.3)^(-1.53547)]
out[Species > 2, V_Laasasenaho1982:=N*0.011197 * D^2.10253 * (0.98600)^D * Hpredicted_rf^3.98519 * (Hpredicted_rf-1.3)^(-2.65900)]

##
fwrite(out[, .(kuv_lohmuo, kuv_lohy, kuv_lohx, kuv_koeala, x, y, pvm, 
               peatland = suo,  kuv_paatyy, sitetype = kuv_kaspai, 
               Layer, Species, D, Hpredicted_rf, BA, Hc=NA,
               N_killedstorm, V_killedstorm, # based on storm inventory assessments
               BA_standtot=kuv_kuvppa,
               BA_layer_tot=PPA, BA_layer_rightbeforestorm=PPA_updated_wharvest, 
               Layer_pos = JAKASE, DevClass = KHLK, Age, 
               Storm_inv_severity, management_suggestion_ctopi, # storm inventory assessments
               damage_pre, damage_reason_pre, wind_damage_pre, damage_class_pre, # susanne's interpretations of previous damages          
               kuv_tuhilm1, kuv_tuhsyn1, kuv_tuhaih1, kuv_tuhaste # orig stand-level damage assessments: appearance, timing, reason, severity
               )], 
       file="/Users/mikkopeltoniemi/Library/CloudStorage/OneDrive-Valtion/Active/Projektit/RESONATE/CaseStudy/2001-myrskyt/resonate-case-inputs-and-storm.txt")




## END RELEVANT CODE--------------------------------------------------


## Consider adding ages if needed, e.g. by modifying this::
foo = out[, .(Age, KHLK, kuv_maaluo, kuv_paatyy,kuv_kaspai, y, Species)]
age.rf = randomForest(Age ~ KHLK + kuv_maaluo + kuv_paatyy + ## Add D
    kuv_kaspai + y + Species, data = na.omit(foo))

out[, Age.pred:=predict(age.rf, newdata=out, type="response")]
out[, Age:=ifelse(!is.na(Age), Age, Age.pred)]
out[, Age.pred:=NULL]






### This is less relevant and deprecated, describes one way of killing trees
## from different categories. 
out = merge(out, mdata[, .(x, y, m_rulu, m_ktil, m_damageseverity)])
out[is.na(m_ktil), m_ktil:=0]

## Prepare a function that removes volume from tallest category, and the from those that are the most stocked.
## Idea is to kill first the seed trees etc and the allow others to die


rem.f = function(Vtot, N, V, m_rulu, Hpred, KHLK) {
ix = which.max(Hpred)
Vtot_post = Vtot
Vtot_post[ix] = Vtot[ix] - V[ix]/1000*m_rulu[ix]
if (Vtot_post[ix] < 0) {
    temp = - Vtot_post[ix]
    Vtot_post[ix] = 0
    ix2 = which.max(Vtot_post)
    Vtot_post[ix2] = Vtot_post[ix2] - temp/V[ix]/1000*V[ix2]/1000
    if (Vtot_post[ix2] < 0) {
        temp = - Vtot_post[ix2]
        Vtot_post[ix2] = 0
        ix3 = which.max(Vtot_post)
        Vtot_post[ix3] = Vtot_post[ix3] - temp/V[ix2]/1000*V[ix3]/1000

        
    }}
Vtot_post
}

rem2.f = function(Vtot, N, V, m_rulu, Hpred, KHLK) {
ix = which.max(Hpred)
Hpred[ix] = 0
N_post = N
N_post[ix] = N_post[ix] - m_rulu[ix]
if (N_post[ix] < 0) {
    toremove = -N_post[ix]
    N_post[ix] = 0
    ix = which.max(Hpred)
    Hpred[ix] = 0
    N_post[ix] = N_post[ix] - toremove
    if (N_post[ix] < 0) {
        toremove = -N_post[ix]
        N_post[ix] = 0
        ix = which.max(Hpred)
        Hpred[ix] = 0
        N_post[ix] = N_post[ix] - toremove
        if (N_post[ix] < 0) {
            toremove = -N_post[ix]
            N_post[ix] = 0
            ix = which.max(Hpred)
            Hpred[ix] = 0
            N_post[ix] = N_post[ix] - toremove
            if (N_post[ix] < 0) {
                toremove = -N_post[ix]
                N_post[ix] = 0
                ix = which.max(Hpred)
                Hpred[ix] = 0
                N_post[ix] = N_post[ix] - toremove
            }            
        }
    }
}
N_post
}


 

out[is.na(B), N:=0]
out[is.na(B), B:=0]
out[B==0, D:=0]
out[B==0, Hpred:=0]
out[B==0, V:=0]
out[B==0, Vtot:=0]
out[B==0, V:=0]
out[B==0, Vtot_post:=0]
out[B==0, Age:=0]
out[B==0, Species:=0]

out[, Vtot_post:=rem.f(Vtot, N, V, m_rulu, Hpred, KHLK), by=.(x,y)]
## there is only one Vtot_post below 0, and that's marginal
out[Vtot_post < 0, Vtot_post:=0]
out[, N_post:=rem2.f(Vtot, N, V, m_rulu, Hpred, KHLK), by=.(x,y)]
## Six sites had really high mortality, more than in preciding NFI there
## were trees, set post harvest density to zero

out[N_post < 0, N_post:=0]


out[, BAfraction_remaining:=1]
out[N > N_post & N > 0, BAfraction_remaining:=N_post/N]
out[N_post < 0, N_post:=0]

## Fraction of losses from volume is thus:
(out[, sum(Vtot)] - out[, sum(Vtot_post)])  / out[, sum(Vtot)]
## --> 1.14% vrt Ihalainen & Aalto: 1.4%

out[, Loss_prcnt:=sum(Vtot-Vtot_post)/sum(Vtot), by=.(x,y)]
out[Layer == 1, Age_class:=cut(Age,breaks = c(20, 40, 60, 80, 100, 120, 140, 400))]

p4 = ggplot(out[Layer == 1], aes(col=Species, y=Loss_prcnt, x=Age_class)) +
    geom_boxplot() + ylab('Percent loss of volume') + xlab('Age')
p4

out[Layer == 1, plot(, sum(Vtot-Vtot_post), col=Species), by = .(x, y)]
foo = out[, .(unique(m_ktil), sum(Vtot), sum(Vtot_post)),  by=.(x,y)]
foo[, plot(V1, V2-V3)]




  





dt2 = merge(jaksot, mdata[, .(lohp=lohkoX, lohi=lohkoX, koeala=ka, lohmuo=lomu, kuvppa, khlk1, khlk2)],
    all.x=TRUE)[!is.na(kuvppa)]
