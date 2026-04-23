
# spruce, 2l with distinctive dimensions
# IDENTICAL LAYERS (BESIDES BA)
# in the resonate kokemäenjoki init data, there are some plots with identical dimensions and species
# (probably because e.g. aspen is converted birch)
# does that make a difference (compared to one-layer setup?)
# --> yes!


# one layer
init_1l <- (array(NA, dim=c(7, 7, 1) , dimnames = list(site=c(1:7), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))

init_1l[,"spec",] <- 3
init_1l[,"h",] <- 16.75 # 16.744851
init_1l[,"dbh",] <- 17
init_1l[,"ba",] <- 16

trun1 <- TransectRun(SiteType=2, defaultThin = 0, ClCut = 0, initVar=init_1l, mortMod=1)

# two layers, sum of BA identical
init_2l <- (array(NA, dim=c(7, 7, 2) , dimnames = list(site=c(1:7), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c(1:2))))

init_2l[,"spec",1] <- 3
init_2l[,"spec",1] <- 2
init_2l[,"h",1] <- 16.75 #16.744851
init_2l[,"h",2] <- 10 #16.744851

init_2l[,"dbh",1] <- 17
init_2l[,"dbh",2] <- 12
init_2l[,"ba",1] <- 12.8
init_2l[,"ba",2] <- 3.2

trun2 <- TransectRun(SiteType=2, defaultThin = 0, ClCut = 0, initVar=init_2l, mortMod=1)

# V
trun1$multiOut[1,,30,1,1]
trun2$multiOut[1,,30,1,1]+trun2$multiOut[1,,30,2,1]

plot(trun1$multiOut[1,,30,1,1], type="l")
lines(trun2$multiOut[1,,30,1,1]+trun2$multiOut[1,,30,2,1], col="red")

# hm. difference in volume throughout the whole modelling period?

# mortality?

trun1$multiOut[1,,42,1,1]
trun2$multiOut[1,,42,1,1]+trun2$multiOut[1,,42,2,1]

# none.

### Looking at first YOS

# BA: higher in 1l
trun2$multiOut[1,1,"BA",1,1]+trun2$multiOut[1,1,"BA",2,1]

trun1$multiOut[1,1,"BA",1,1]



# D: in 1l higher than in each of the two in 2l

trun2$multiOut[1,1,"D",1,1]
trun2$multiOut[1,1,"D",2,1]

trun1$multiOut[1,1,"D",1,1]


# H: same
trun2$multiOut[1,1,"H",1,1]
trun2$multiOut[1,1,"H",2,1]

trun1$multiOut[1,1,"H",1,1]


# N identical
trun2$multiOut[1,1,"N",1,1]+trun2$multiOut[1,1,"N",2,1]

trun1$multiOut[1,1,"N",1,1]

# (small) difference right from the start, with larger dimensions in the 1l configuration
# but this includes first year of simulation
# init should also be present in trunX

trun1$multiInitVar
trun2$multiInitVar


# --> aha, with identical inputs otherwise, there is a longer crown in 1l setup (and larger Ac)


initdemo<- data.frame(trun1$multiInitVar[1,,1])
initdemo[,2] <- trun2$multiInitVar[1,,1]
initdemo[,3] <- trun2$multiInitVar[1,,2]

names(initdemo) <- c("1l", "2l_layer1" , "2l_layer2")

round(initdemo, 3)
initdemo_div_birch_us.spruce <- round(initdemo, 3)

