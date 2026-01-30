rm(list = ls())
graphics.off()
# quartz()

library(ggplot2)


#############
##Model skeleton
#############

##set up parameter values
sP <- 0.5
kP <- 240
lP <- 2.68275
hP <- 300
sL <- 0.07
kL <- 870
lL <- 2.68275
hL <- 400
sH <- 0.5
kH <- 970
lH <- 3.1682
hH <- 1000
fC <- 1
eC <- 1.85
mC <- 0
fM <- 1.5
eM <- 0.6
mM <- 0
mW <- 0
b <- 0.8
g <- 0.38
dC <- 460
dM <- 46
mW <- 0.1 #wolf hunting
mM <- 0.1 #Moose hunting



nsteps <- 200
pop.df.0 <- data.frame(time=1:nsteps,P=numeric(nsteps),L=numeric(nsteps),H=numeric(nsteps),C=numeric(nsteps),M=numeric(nsteps),W=numeric(nsteps))

pop.df.0 <- within(pop.df.0,{
  P[1] <- 240
  L[1] <- 870
  H[1] <- 970
  C[1] <-7
  M[1] <-25
  W[1] <-8
})


for(t in 2:nsteps){
  pop.df.0 <- within(pop.df.0,{
    
    plant.birth <- sP*P[t-1]*(1-(P[t-1]/kP))
    plant.death <- (C[t-1]*lP*P[t-1])/(hP+P[t-1])
    P[t] <- max(0, P[t-1]+plant.birth-plant.death) ##plants consumed by Caribou
    
    lichen.birth <- sL*L[t-1]*(1-(L[t-1]/kL))
    lichen.death <- (C[t-1]*lL*L[t-1])/(hL+L[t-1])
    L[t] <- max(0, L[t-1]+lichen.birth-lichen.death) ##lichen consumed by Caribou
    
    forage.birth <- sH*H[t-1]*(1-(H[t-1]/kH))
    forage.death <- (M[t-1]*lH*H[t-1])/(hH+H[t-1])
    H[t] <- max(0, H[t-1]+forage.birth-forage.death) ##plants consumed by Moose
    
    caribou.growth <- (C[t-1]*fC)*(L[t-1]/(L[t-1]+hL))*(P[t-1]/(P[t-1]+hP))
    caribou.death <- C[t-1]*(1-(P[t-1]/(P[t-1]+hP)))*(1-(L[t-1]/(L[t-1]+hL)))
    caribou.pred <- (W[t-1]*eC*C[t-1])/(C[t-1]+dC)
    C[t] <- max(0, C[t-1]+caribou.growth-caribou.death-caribou.pred) #Caribou populations
    
    moose.growth <- (M[t-1]*fM)*(H[t-1]/(H[t-1]+hH))
    moose.death <- M[t-1]*(1-(H[t-1]/(H[t-1]+hH)))
    moose.pred <- (W[t-1]*eM*M[t-1])/(M[t-1]+dM)
    #moose.hunt <- M[t-1]*mM
    M[t] <- max(0, M[t-1]+moose.growth-moose.death-moose.pred) #Moose populations #-moose.hunt
    
    wolf.growth <- W[t-1]*b*((C[t-1]/(C[t-1]+dC))+(M[t-1]/(M[t-1]+dM)))
    wolf.death <- W[t-1]*g
    #wolf.hunt <- W[t-1]*mW
    W[t] <- max(0, W[t-1]+wolf.growth-wolf.death) #Wolf populations #-wolf.hunt
  })
}


colors <- c("Plants"="green","Lichen"="cyan","Shrubs"="darkgreen","Caribou"="red","Moose"="brown","Wolf"="grey")
ggplot(data = pop.df.0)+
  geom_line(mapping=aes(x=time,y=P,color="Plants")) +
  geom_line(mapping=aes(x=time,y=L,color="Lichen")) +
  geom_line(mapping=aes(x=time,y=H,color="Shrubs")) +
  geom_line(mapping=aes(x=time,y=C,color="Caribou")) +
  geom_line(mapping=aes(x=time,y=M,color="Moose")) +
  geom_line(mapping=aes(x=time,y=W,color="Wolf")) +
  geom_hline(yintercept=0,color="darkgrey") +
  geom_vline(xintercept=0,color="darkgrey") +
  labs(x = "Time", y = "Densities", color="Legend")+
  scale_color_manual(values = colors)+
  ggtitle("No Management")


