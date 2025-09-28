#LOAD THE NECESSARY PACKAGES (INSTALL USING 'install.packages()', IF NOT ALREADY DOWNLOADED)

#library(rgdal)
library(sf)
library(terra)
library(trip)
library(sp)
library(dplyr)
library(FactoClass)
library(diveMove)
library(TrackReconstruction)
library(tidyr)
library(lubridate)
library(trajr)
library(raster)
library(ggplot2)
library(ggfortify)
library(olsrr)
library(factoextra)

######## STEP 1: SPEED-FITLERING THE GPS MOVEMENT DATA ########

#READ IN THE GPS FILE (SHOULD BE IN CSV FORMAT WITH THE COLUMNS: 'DateTime','Latitude','Longitude')

getwd()
setwd("D:/")
fp<-file.path("D:/unfiltered_GPS.csv")
asl<-read.csv(fp,na.strings="", as.is=TRUE)

#CREATE AN ID COLUMN (REQUIRED FOR THE SPEED-FILTERING FUNCTION)

asl$id<-0
asl$id<-1

#CHECK FOR AND REMOVE ANY DUPLICATED ROWS

d<-asl[!duplicated(asl$DateTime), ]

#FORMAT THE DATETIME COLUMN

d$DateTime <- as.POSIXct(d$DateTime, format = '%Y-%m-%d %H:%M:%S')

#REMOVE ANY 'NA' VALUES FROM THE DATAFRAME

d<-d[!is.na(d$Longitude)&!is.na(d$Latitude)&!is.na(d$DateTime),]

#CONVERT THE LATITUDES/LONGITUDES TO A SPATIAL OBJECT FORMAT

coordinates(d)<-c("Longitude","Latitude")

#CHECK THAT THE COORDINATES CONVERTED CORRECTLY

str(d)

#CREATE A TRIP OBJECT (SEE THE 'trip' PACKAGE VIGNETTE FOR MORE INFORMATION)

tr<-trip(d,c("DateTime","id"),correct_all = TRUE)

#CHECK THE STRUCTURE OF THE DATAFRAME TO ENSURE THAT THE TRIP OBJECT WAS CREATED CORRECTLY

str(tr)

#STANDARDISE THE LOCATIONS BY THE COORDINATE REFERENCE SYSTEM (CRS)

proj4string(d)<-CRS("+proj=longlat")

#APPLY THE MCDONNELL SPEED FILTER TO REMOVE ERRONEOUS LOCATIONS ABOVE A SPEED THRESHOLD (E.G. 'max.speed=x')
#(REFER TO THE 'trip' PACKAGE VIGNETTE FOR MORE INFORMATION)

tr$ok<-speedfilter(tr,max.speed=6)

#SUBSET THE LOCATIONS THAT PASSED THE SPEED FILTER

tr1<-subset(tr,tr$ok=="TRUE")

#CHECK WHAT PERCENTAGE OF THE LOCATIONS PASSED THE SPEED FILTER

nrow(tr1)/nrow(tr)*100

#PLOT THE FILTERED AND UNFILTERED LOCATIONS TO COMPARE

par(mfrow=c(1,2))
plot(tr,pch=19,cex=0.2,col="black")
lines(tr)
degAxis(1)
degAxis(2)

plot(tr1,pch=19,cex=0.2,col="black")
lines(tr1)
degAxis(1)
degAxis(2)

#COERCE THE SPEED-FILTERED LOCATIONS TO A NEW DATAFRAME

tr1d<-as.data.frame(tr1)

#CHECK AGAIN THAT THE LOCATIONS ARE CORRECT

par(mfrow=c(1,1))
dev.new()
plot(tr1d$Longitude,tr1d$Latitude,pch=19,cex=0.2,col="black")

#REMOVE ANY UNNECESSARY COLUMNS

tr1d$id<-NULL
tr1d$ok<-NULL

#SAVE THE SPEED-FITLERED GPS FILE

setwd("D:/")
write.table(tr1d,"speedfiltered_track.csv",sep=",",col.names = TRUE,row.names = FALSE)

######## STEP 2: ANALYSING DIVES ########

#LOAD THE DIVE (TDR) DATA
#(SHOULD BE IN CSV FORMAT WITH THE COLUMNS: 'DateTime' AND 'Depth'. DEPTHS NEED TO BE POSITIVE INTEGERS FOR 'diveMove' PACKAGE)

setwd("D:/")
fp<-file.path("D:/dive_data.csv")
sfp<-system.file(fp, package="diveMove")
srcfn<-basename(sfp)
tdrX<-read.csv(fp,na.strings="", as.is=TRUE)

#CHECK THAT THE FILE WAS READ IN CORRECTLY

str(tdrX)

#FORMAT THE DATETIME COLUMN

date.time<-paste(tdrX$DateTime)
tdr.time<-as.POSIXct(date.time,format = '%Y-%m-%d %H:%M:%S')

#CREATE A DIVEMOVE OBJECT
#(HERE THE TDR DATA IS AT 1Hz RESOLUTION, SO 'dtime=1', SEE THE 'diveMove' VIGNETTE FOR MORE DETAILS)

dive<-createTDR(tdr.time, tdrX$Depth,concurrentData = tdrX[, -c(1:2)],dtime=1, file=srcfn)

#PLOT THE DIVEMOVE OBJECT TO CHECK THAT THE DATA WERE CONVERTED CORRECTLY

plotTDR(dive)

#SHOW THE DETAILS OF THE DIVEMOVE OBJECT

show(dive)

#RUN THE DIVEMOVE MODEL
#'zoc.method': NEED TO VISUALLY INSPECT  THE DATA TO DETERMINE THE APPROPRIATE OFFSET VALUE/S
#'dive.thr': MINIMUM DEPTH (m) THRESHOLD TO IDENTIFY INDIVIDUAL DIVES
#'knot.factor': SMOOTHES THE DATA OVER 'x' STEPS, WITH 1Hz DATA 'knot.factor=20' SMOOTHES THE DATA OVER 20 SECONDS
#'dive.model': USE A UNIMODAL MODEL BECAUSE THE DIVER (PINNIPED) RETURNS TO THE SURFACE TO BREATHE
#(REFER TO THE 'diveMove' PACKAGE VIGNETTE FOR MORE DETAILS ON THE MODEL SPECIFICATIONS)

dcalb<-calibrateDepth(dive,zoc.method = "offset",offset=0,dive.thr=3,descent.crit.q = 0.01,
                      ascent.crit.q =0,knot.factor = 20, dive.model = "unimodal") 

#SHOW THE DETAILS FOR THE DIVEMOVE MODEL

show(dcalb)
str(dcalb)

#PLOT THE DIVE PHASES OF THE DIVEMOVE MODEL

plotTDR(dcalb,what="phases")

#PLOT A SUBSET OF THE DIVES (TO ENSURE THAT THE MODEL FUNCTIONED CORRECTLY, E.G. IDENTIFIED BOTTOM PHASES ARE ACTUALLY AT THE BOTTOM OF THE DIVES)

plotTDR(dcalb,diveNo=100:120, what="phases")

#GET THE STATISTICS FOR THE DIVE RECORD (E.G. MEAN, MINIMUM, AND MAXIMUM BOTTOM/DIVE/ASCENT TIMES ETC)

tdrX<-diveStats(dcalb)

#COERCE THE DIVEMOVE MODEL TO A DATAFRAME WITH ALL THE DIVE PHASES INCLUDED

dcalb.df<-data.frame(dive_phases=dcalb@dive.phases,
                     tdr_time=dcalb@tdr@time,depth=dcalb@tdr@depth,gross_activity=dcalb@gross.activity,
                     dive_activity=dcalb@dive.activity)


#SAVE THE TOTAL DIVE RECORD

write.table(dcalb.df,"divemodel.csv",sep=",",col.names = TRUE,row.names = FALSE)

#CLEAN THE DIVE ANALYSIS FILE FOR USE IN THE 'TrackReconstruction' PACKAGE

a<-dcalb.df
a<-a[c(-4,-5,-6,-7,-8,-9,-10)]
a$DateTime<-0
a$DateTime<-a$tdr_time
a$Depth<-0
a$Depth<-a$depth
a$Phases<-0
a$Phases<-a$dive_phases
a<-a[c(-1,-2,-3)]

#SAVE THE CLEANED DIVE ANALYSIS FILE

write.table(a,"dives_forTrackReconstruction.csv",sep=",",col.names = TRUE,row.names = FALSE)

######## STEP 3: RUN DEAD-RECKONING IN THE 'TrackReconstruction' PACKAGE ########

#READ IN THE SPEED-FILTERED GPS FILE (SHOULD BE IN CSV FORMAT WITH THE COLUMNS: 'DateTime','Latitude','Longitude')

setwd("D:/")
fp<-file.path("D:/speedfiltered_track.csv")
GPS<-read.csv(fp,na.strings="", as.is=TRUE)

#RENAME THE COORDINATE COLUMNS (THIS IS NECESSARY TO RUN THE DATA IN THE 'TrackReconstruction' PACKAGE)

GPS$x<-0
GPS$y<-0
GPS$x<-GPS$Longitude
GPS$y<-GPS$Latitude

#REMOVE THE ORIGINAL LATITUDE/LONGITUDE COLUMNS

GPS<-GPS[c(-2,-3)]

#LOAD THE TRIAXIAL ACCELEROMETER/MAGNETOMETER DATA
#(SHOULD BE IN CSV FORMAT WITH THE COLUMNS: 'DateTime','AccSurge','AccSway','AccHeave','MagSurge','MagSway','MagHeave')

setwd("D:/")
fp1<-file.path("D:/accmag_data(RAW).csv")
acc<-read.table(fp1,sep = ",",header=T)

#FORMAT THE ACCELEROMETER/MAGNETOMETER DATAFRAME

colnames(acc)<-c("DateTime","AccSurge","AccSway","AccHeave","MagSurge",
                 "MagSway","MagHeave")

#CONVERT THE DATETIME FORMAT FROM H:M:SS:SSS TO FRACTIONAL SECONDS (THE 'TrackReconstruction' PACKAGE DOES NOT RECOGNISE MILLISECONDS)

acc$DateTime<-as.POSIXct(acc$DateTime,format="%Y-%m-%d %H:%M:%OS")

#CHECK THAt THE FORMAT OF THE DATETIME COLUMN IS CORRECT

str(acc)

#SUBSET THE ACCELEROMETER/MAGNETOMETER DATAFRAME BY THE START AND END TIMES OF THE FORAGING TRIP (ENSURE THIS MATCHES THE GPS AND TDR FILES, AMEND DATETIMES IF NOT)

acc1<-acc[with(acc,DateTime >= "2021-10-12 17:23:47" & DateTime <= "2021-10-15 01:30:46"), ]

#SAVE THE CLEANED ACCELEROMETER/MAGNETOMETER DATAFRAME

write.table(acc1,"accmag_data(cleaned).csv",sep=",",col.names = TRUE,row.names = FALSE)

#LOAD THE DIVE ANALYSIS DATAFRAME (SHOULD BE IN CSV FORMAT WITH THE COLUMNS: 'PHASES', 'DATETIME', 'DEPTH')

setwd("D:/")
fp2<-file.path("D:/dives_forTrackReconstruction.csv")
dive<-read.table(fp2,sep = ",",header=T)

#ENSURE THAT THE DATETIME FORMAT IS CORRECT

dive$DateTime<-as.POSIXct(dive$DateTime,format="%Y-%m-%d %H:%M:%S")

#CHECK THAT THE STRUCTURE OF THE DIVE DATAFRAME IS CORRECT

str(dive)

#CHECK THAT THE STRUCTURE OF THE ACCELEROMETER/MAGNETOMETER DATAFRAME IS CORRECT

str(acc1)

#BIND THE ACCELEROMETER/MAGNETOMETER DATAFRAME WITH THE DIVE DATAFRAME, BY THE 'DateTime' COLUMN

bb<-full_join(acc1,dive,by="DateTime")

#SAVE THE TIME MATCHED ACCELEROMETER/MAGNETOMETER/DIVE DATAFRAME

write.table(bb,"timematched_acc_mag_depth.csv",sep=",",col.names = TRUE,row.names = FALSE)

#STANDARDISE THE ACCELEROMETER/MAGNETOMETER DATA
#(NEED TO USE THE COMPLETE ACCELEROMETER/MAGNETOMETER DATAFRAME FROM THE DEPLOYMENT, TO INCLUDE THE PRE-DEPLOYMENT CALIBRATION MEASUREMENTS)
#USE THE MAXIMUM/MINIMUM VALUES RECORDED ON ALL 3 AXES FOR BOTH THE ACCELEROMETER AND MAGNETOMETER DATA FROM THE PRE-DEPLOYMENT CALIBRATION, TO STANDARDISE THE DATA
#(REFER TO THE 'TrackReconstruction' PACKAGE VIGNETTE FOR MORE INFORMATION)

#GET THE MAXIMUM AND MINIMUM VALUES FOR THE ACCELEROMETER AND MAGNETOMETER DATA

summary(acc)

#THE ORDER FOR THE STANDARDISATION CODE IS: (MSurge,MHeave,MSway,ASurge,
#                          AHeave,ASway (all 1 or -1),
#                          MSurge min,MSurge max,
#                          MHeave min,MHeave max,
#                          MSway min, MSway max,
#                          ASurge min, ASurge max,
#                          AHeave min, AHeave max,
#                          ASway min, ASway max)

#STANDARDISE THE ACCELEROMETER AND MAGNETOMETER DATA

betas<-Standardize(1,1,1,1,1,1,
                   -1315.5,1423.5,
                   -9762.0,1458.0,
                   -16312.5,2080.5,
                   -4.0038,3.9960,
                   -4.0038,3.9960,
                   -4.0038,3.99600)

#CHECK THAT THE VALUES ARE CORRECT

betas

#SET THE DECLINATION/INCLINATION VALUES FOR THE STUDY AREA (FROM THE WORLD MAGNETIC CALCULATOR: http://www.geomag.bgs.ac.uk/data_service/models_compass/wmm_calc.html)

decinc<-c(7.698,-68.012)

#REMOVE ANY 'NA' VALUES IN THE ACCELEROMETER/MAGNETOMETER/DIVE DATAFRAME

bb<-bb[!is.na(bb$DateTime)&!is.na(bb$AccSurge)&!is.na(bb$AccSway)
       &!is.na(bb$AccHeave)&!is.na(bb$MagSurge)&!is.na(bb$MagSway)&!is.na(bb$MagHeave)&!is.na(bb$Depth),]

#DEAD-RECKONING OF THE ACCELEROMETER/MAGNETOMETER/DIVE DATA IN THE 'TrackReconstruction' PACKAGE
#'Hz': SPECIFY THE SAMPLING FREQUENCY OF THE MAGNETOMETER DATA
#'RmL': RUNNING MEAN LENGTH TO SMOOTH THE DATA (E.G. ‘RmL=3’ SMOOTHES THE DATA OVER 3 SECONDS)
#'DepthHz': SAMPLING FREQUENCY OF THE DIVE DATA
#'SpdCalc' AND 'MaxSpd': SPECIFY THE SPEED CALCULATION TO RECONSTRUCT THE FORAGING PATH
#(SEE THE 'TrackReconstruction' PACKAGE VIGNETTE FOR MORE DETAILS ON THE MODEL SPECIFICATIPNS)

DRoutput<-DeadReckoning(bb,betas,decinc,Hz = 2, RmL = 3, DepthHz = 1, SpdCalc = 3, MaxSpd = 6)

#SAVE THE DEAD-RECKONED CALCULATION FILE

write.table(DRoutput,"deadreckoned_computation.csv",sep=",",col.names = TRUE,row.names = FALSE)

#PLOT THE DEAD-RECKONING CALCULATION

dev.new()
plot(DRoutput$Ydim,DRoutput$Xdim)

#FORMAT THE GPS DATA FOR GEOREFERENCING THE DEAD-RECKONED CALCULATION
#(CHECK AGAIN THAT THE GPS FORMATTING IS CORRECT, THE COLUMNS SHOULD BE IN THE ORDER: 'DateTime','Latitude', 'Longitude')

str(GPS)

#FORMAT THE GPS DATA BY CONVERTING THE LATITUDES/LONGITUDES TO RADIANS AND CALCULATING BEARINGS AND DISTANCES BETWEEN THE CONSECUTIVE LOCATIONS

gpsformat<-GPStable(GPS)

#CHECK THAT THE GPS DATA TRANSFORMED CORRECTLY

dev.new()
plot(gpsformat$Longitude,gpsformat$Latitude,pch=19,cex=0.2)
plot(GPS$Longitude,GPS$Latitude,add=T,pch=19,cex=0.2,col="red")

#SAVE THE RADIANS DATAFRAME

write.table(gpsformat,"GPS_radians.csv",sep=",",col.names = TRUE,row.names = FALSE)

#CHECK THE STRUCTURE OF BOTH THE DEAD-RECKONED AND RADIANS FILES

str(gpsformat)
str(DRoutput)

#ENSURE THAT THE DATETIME FORMAT OF BOTH THE DATAFRAMES IS CORRECT

gpsformat$DateTime<-as.POSIXct(gpsformat$DateTime)
DRoutput$DateTime<-as.POSIXct(DRoutput$DateTime)

#GEOREFERENCING THE DEAD-RECKONED MOVEMENT DATA
#(THIS PROCESS TAKES QUITE A WHILE, DEPENDING ON THE SIZE OF THE DATAFRAME)

georefd<-GeoRef(DRoutput,gpsformat)

#PLOT THE GEOREFERENCED DEAD-RECKONED FORAGING PATH AND ENSURE THAT THE FUNCTION HAS WORKED CORRECTLY
#(PLOTTING CAN TAKE QUITE A LONG TIME TO COMPUTE WITH HIGH ACCELEROMETER/MAGNETOMETER SAMPLING FREQUENCIES)

dev.new()
plot(georefd$Longitude,georefd$Latitude,pch=19,cex=0.2,col="black")

#COMPARE THE GEOREFERENCED PATH WITH THE SPEED-FILTERED GPS TO ENSURE THAT THE LOCATIONS MATCH UP CORRECTLY

points(asl$Longitude,asl$Latitude,add=T,pch=19,cex=0.2,col="red")

#INDEX THE GEOREFERENCED DATAFRAME (IF YOU WANT TO DOWNSAMPLE THE DATA TO SPEED UP THE PROCESSSING TIMES FOR PLOTTING ETC)

georefd$index<-1:nrow(georefd)

#DOWNSAMPLE THE DATA FROM 25Hz TO 1Hz

r<-georefd[seq(1,nrow(georefd), 25), ]

#REMOVE ANY UNNECESSARY COLUMNS (E.G. 'LatRad', 'LongRad', 'NewX', 'NewY', 'Bearing', 'Index') 

r<r[c(-3,-4,-9,-10,-11,-12)]

#SAVE THE GEOREFERENCED DEAD-RECKONED FORAGING PATH (SHOULD BE IN CSV FORMAT WITH THE COLUMNS: 'DateTime','Distance','Latitude','Longitude','Depth','Phases','DRCalcSpeed')

write.table(georefd,"georeferenced_deadreckoned_track_25Hz.csv",sep=",",col.names = TRUE,row.names = FALSE)
write.table(r,"georeferenced_deadreckoned_track_1Hz.csv",sep=",",col.names = TRUE,row.names = FALSE)

######## STEP 4: ANALYSIS OF BOTTOM-USE BY AUSTRALIAN SEA LIONS #########

#CALCULATE THE DISTANCE FROM THE COLONY FOR EACH LATITUDE/LONGITUDE LOCATION 

haversine <- function(lat1, lon1, lat2, lon2) {
  radius <- 6371
  lat1 <- r$Latitude * pi/180
  lon1 <- r$Longitude * pi/180
  lat2 <- r$Collat * pi/180
  lon2 <- r$Collong * pi/180
  dlat <- lat2 - lat1
  dlon <- lon2 - lon1
  a <- sin(dlat/2)^2 + cos(lat1) * cos(lat2) * sin(dlon/2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1-a))
  dist <- radius * c
  return(dist)
}
dist <- numeric(0)
for (i in 2:nrow(r)) {
  distance_km <- haversine(r$Latitiude, r$Longitude, r$Collat, r$Collon)
  distances <- c(dist, distance_km)
}
print(distances)
coldist<-as.data.frame(distances)
r<-cbind(r,coldist)

#INDEX THE GEOREFERENCED DEAD-RECKONED FILE

r$index<-1:nrow(r)

#SUBSET ALL THE BOTTOM PHASES

bot<-subset(r,Phases=="B")

#RUN A LOOP TO INDEX EACH BOTTOM PHASE FOR EACH DIVE ('i<x' IS THE TOTAL NUMBER OF DATA ROWS)

bot$diff<-0
i<-1
while (i<60644){
  bot$diff[i+1] = bot$index[i+1] - bot$index[i]
  i=i+1
}

#REPLICATE THE INDEX COLUMN SO THE DATAFRAME CAN BE DOUBLE-CHECKED LATER

bot$newdive<-bot$diff

#CREATE A NEW DATAFRAME WITH '1' TO INDEX EACH SUCCESSIVE DIVE

a<-mutate(bot,indivdives = ifelse(newdive > 1,"1","0"))

#CHECK HOW MANY DIVES THERE ARE IN TOTAL
#(NOT ALL DIVES NECESSARILY HAVE BOTTOM PHASES, SOME MAY BE QUICK NEAR-COLONY DIVES)

table(a$indivdives)

#INDEX THE DATAFRAME SO THAT EVERY ROW (OR SECOND) OF THE BOTTOM PHASE HAS AN ID FOR WHAT DIVE NUMBER IT IS

a$diveindex<-cumsum(a$indivdives)

#ADD '1' SO THE FIRST DIVE IS 'DIVE 1' AND NOT 'DIVE 0'

a$diveindex<-a$diveindex + 1

#REMOVE THE VERY FIRST ROW OF THE DATAFRAME TO CALCULATE THE DIVE METRICS CORRECTLY

a<-a[2:60644, ]

#CHECK THE STRUCTURE OF THE DATAFRAME

table(a$indivdives)

#REMOVE THE FIRST ROW FOR EACH DIVE SO THE DIVE METRICS CAN BE CALCULATED CORRECTLY
#(CREATE A NEW DATAFRAME TO DO THIS, WHICH MAKES IT EASIER TO TRACK THE PROGRESS OF ANALYSES)

c<-a[!(a$indivdives==1),]

#CALCULATE TOTAL BOTTOM DISTANCE PER DIVE

bdist<-aggregate(c$DistanceKm,by=list(diveindex=c$diveindex),FUN=sum)
bdist$bdist<-bdist$x

#CALCULATE MEAN BOTTOM SPEED PER DIVE

bspeed<-aggregate(c$DRCalcSpd,by=list(diveindex=c$diveindex),FUN=mean)
bspeed$speed<-bspeed$x

#CALCULATE MEAN BOTTOM DEPTH PER DIVE

bdepth<-aggregate(c$Depth.x,by=list(diveindex=c$diveindex),FUN=mean)
bdpeth$meanbdepth<-bdepth$x

#CALCULATE MAXIUM BOTTOM DEPTH PER DIVE

mdepth<-aggregate(c$Depth.x,by=list(diveindex=c$diveindex),FUN=max)
mdepth$maxdepth<-mdepth$x

#CALCULATE THE STANDARD DEVIATION FOR BOTTOM DEPTH PER DIVE

sddepth<-aggregate(c$Depth.x,by=list(diveindex=c$diveindex),FUN=sd)
sddepth$sd<-sddepth$x

#CALCULATE MEAN DISTANCE FROM THE COLONY PER DIVE

coldist<-aggregate(c$coldist,by=list(diveindex=c$diveindex),FUN=mean)
coldist$coldist<-coldist$x

#THEN BIND THESE PREDICTOR VARIABLES TOGETHER

v<-cbind(bdist,bspeed,bdepth,mdepth,sddepth,coldist)

#CALCULATE THE ELAPSED TIME (REQUIRED TO CALCULATE TOTAL BOTTOM TIME)
#FIRST CHECK THE DATA STRUCTURE

str(c)

#ENSURE THAT THE DATETIME COLUMN IS FORMATTED CORRECTLY

c$DateTime<-as.POSIXct(c$DateTime,format="%Y-%m-%d %H:%M:%S")

#CREATE A UNIX TIMESTAMP FROM THE DATETIME COLUMN (REQUIRED TO CALCULATE ELAPSED TIME)

c$time<-0
c$time<-as.numeric(c$DateTime)

#CREATE A LOOP TO CALCULATE ELAPSED TIME (IN SECONDS)

c$time.lag<-0
i<-1
while (i<60115){
  c$time.lag[i+1] = c$time[i+1] - c$time[i]
  i=i+1
}

#CREATE A NEW DATAFRAME WITH A COLUMN INDEXING '1' FOR EACH INDIVIUDAL DIVE

n<-mutate(c,nd = ifelse(time.lag > 1,"1","0"))

#REMOVE THE FIRST ROW OF EACH DIVE TO CALCULATE BOTTOM TIME CORRECTLY

c<-c[!(c$nd==1),]

#CALCULATE TOTAL BOTTOM TIME PER DIVE

btime<-aggregate(c$time.lag,by=list(diveindex=c$diveindex),FUN=sum)
btime$btime<-btime$x

#BIND THE BOTTOM TIME DATAFRAME WITH THE PREDICTOR VARIABLE DATAFRAME CREATED ABOVE

v<-cbind(v,btime)

#REMOVE ALL UNNECESSARY COLUMNS
#(THIS SHOULD RESULT IN A DATAFRAME WITH THE COLUMMS: 'diveindex', 'bdist', 'bspeed', 'bdepth', 'mdepth','sddepth','coldist','btime')

#CALCUATE TIME AT DEPTH PER DIVE

v$btm<-v$btime/v$mdepth

#CALCULATE DEPTH VARIABILITY PER DIVE

v$deptvar<-v$sddepth/v$bdepth

#CALCULATE BOTTOM SINUOUSITY PER DIVE

sinuo<-TrajFromCoords(r, xCol = 5, yCol = 4, timeCol = 1)
str(c)
ccsplit<-split(sinuo, sinuo$diveindex)
output<-matrix(ncol=1,nrow=522)
for(i in 1:length(ccsplit)){
  output[i,]<-(TrajSinuosity2(ccsplit[[i]],compass.direction = NULL))
}
sin<-as.data.frame(output)

#BIND THE SINUOSITY DATAFRAME WITH THE PREDICTOR VARIABLE DATAFRAME CREATED ABOVE

v<-cbind(v,sin)

#REMOVE THE 'sddepth','bdepth' AND 'mdepth' COLUMNS (THESE ARE NOT REQUIRED FOR FURTHER ANALYSES)

v$sddepth<-NULL
v$mdepth<-NULL
b$bdepth<-NULL

#COLLECT THE TIMESTAMPS AND THE LATITUDES/LONGITUDES FOR EACH DIVE
#FIRST CREATE AN OBJECT FOR THE FIRST ROW

time1<-a[(a$DateTime=="2021-10-13 02:14:35"),]

#THEN COLLECT THE TIMESTAMPS AND THE LATITUDES/LONGITUDES OF THE FIRST ROW OF ALL OTHER DIVES

times<-a[(a$indivdives==1),]

#BIND THESE TWO DATAFRAMES TOGETHER

times<-rbind(time1,times)

#REMOVE ANY UNNECESSARY COLUMNS THAT ARE NO LONGER REQUIRED 
#(THE DATAFRAME SHOULD HAVE THE COLUMNS: 'DateTime', 'Latitude', 'Longitude', 'diveindex')

#BIND THIS DATAFRAME WITH THE PREDICTOR VARABLE DATAFRAME BY THE 'diveindex' COLUMN
#(THE DATAFRAME SHOULD HAVE THE COLUMNS: 'diveindex','DateTime','Latitude','Longitude','bdist','bspeed','coldist','btime','btm','depthvar','sin')

g<-merge(times,v,by="diveindex",allow.cartesian=TRUE)

#SAVE THE BOTTOM-USE ANALYSIS DATAFRAME

write.table(g,"preclusters_data.csv",sep=",",col.names = TRUE,row.names = FALSE)

######## STEP 5: K-MEANS CLUSTER ANALYSIS OF BOTTOM-USE BY AUSTRALIAN SEA LIONS ########

#RUN A PEARSON CORRELATION TEST (TO TEST FOR CO-LINEARITY OF THE PREDICTOR VARIABLES)
#FIRST REMOVE ANY NONVARIABLE COLUMNS (CREATE A NEW OBJECT FOR THIS)

h<-g[c(-1,-2,-3,-4)]

#CHECK THE DATAFRAME STRUCTURE

summary(h)

#RUN THE PEARSON CORRELATION TEST

cor(h,method = c("pearson"))

#REMOVE ANY HIGHLY CORRELATED VARIABLES (>0.750)

h$bspeed<-NULL
h$coldist<-NULL

#TEST AGAIN TO ENSURE ALL HIGHLY CORRELATED AVRIABLES HAVE BEEN REMOVED

cor(h,method = c("pearson"))

#Z-SCORE STANDARDISE THE DATA FOR K-MEANS CLUSTER ANALYSIS

cmeans<-apply(h,2,mean)
sds<-apply(h,2,sd)
nor<-scale(h,center = cmeans,scale = sds)

#COERCE THE STANDARDISED DATA TO A DATAFRAME

nor<-as.data.frame(nor)

#CHECK THE STRUCTURE AND ENSURE THAT THE DATA WERE STANDARDISED CORRECTLY

summary(nor)

#RUN K-MEANS CLUSTERING (PICK AN INITIAL CLUSTER NUMBER TO START WITH, E.G. 3)

km<-kmeans(nor,3)

#CREATE AN AVERAGE SILHOUETTE WIDTH PLOT (TO FIND THE OPTIMAL NUMBER OF CLUSTERS TO GROUP THE DATA BY, USING THE AVERAGE SILHOUETTE WIDTH METHOD)

fviz_nbclust(nor,km,method="silhouette")

#RUN K-MEANS CLUSTERING AGAIN WITH THE OPTIMAL NUMBER OF CLUSTERS

km<-kmeans(nor,2)

#ASSESS THE CLUSTERING MODEL

km

#GET THE AVERAGE WIDTH SILHOUETTE SCORE FOR THE MODEL

sil<-silhouette(km$cluster,dist(nor))
fviz_silhouette(sil,label=FALSE, print.summary = TRUE)

#PLOT THE PRINCIPAL COMPONENTS OF THE K-MEANS CLUSTERING MODEL TO VISUALISE THE PARTITIONING OF THE DATA

dev.new()
autoplot(km,nor,frame=TRUE)

#GET THE CENTEROID MEANS FOR EACH STANDARDISED PREDICTOR VARIABLE

km$centers

#COERCE THESE CENTROIDS TO A DATAFRAME

sb1means<-as.data.frame(km$centers)

#SAVE THE CENTROIDS DATAFRAME

setwd("D:/")
write.table(sb,"kmcluster_centroids.csv",sep=",",col.names = TRUE,row.names = FALSE)

#GET THE CLUSTER GROUPING FOR EACH DIVE

clust<-as.data.frame(km$cluster)

#BIND THIS WITH THE STANDARDISED DATA

clust<-cbind(clust,nor)

#CREATE A NEW COLUMN WITH A CLUSTER ID FOR EACH DIVE

clust$cluster<-clust$`km$cluster`

#PERFORM ITERATIVE BACKWARDS STEPWISE REGRESSIONS (FOR IDENTIFYING THE MOST PARSIMONIUS MODEL AND ITS INCLUDED PREDICTOR VARIABLES)

lrmodel<-lm(cluster~btime+btm+deptvar+sin+bdist,data=clust)

#ASSESS THE MODEL PERFORMANCE

summary(lrmodel)

#CREATE AN OBJECT TO ASSESS ALL POSSIBLE MODEL COMBINATIONS

stwrg<-ols_step_all_possible(lrmodel)

#RUN BACKWARDS STEPWISE REGRESSIONS ITERATIVELY WITH K-MEANS CLUSTERING TO IDENTIFY THE MOST PARSIMONIUS MODEL AND THE SIGNIFICANT VARIABLES

ols_step_backward_p(lrmodel,prem=0.1)

#ASSESS THE BACKWARDS STEPWISE REGRESSIONS

step(model,direction="backward")

#BIND THE K-MEANS CLUSTERING DATAFRAME WITH THE TIMESTAMPED LATITUDE AND LONGITUDE DATA FOR EACH DIVE (ONCE THE MOST PARSIMONIOUS MODEL IS IDENTIFIED)

botuse<-cbind(g,clust)

####REMOVE ANY UNECESSARY COLUMNS (E.G. THE ORIGINAL UNSTANDARDISED VARIABLE COLUMNS)

#SAVE THE K-MEANS CLUSTERING DATFRAME
#(THE DATAFRAME SHOULD BE IN CSV FORMAT WITH THE COLUMNS: 'diveindex','DateTime','Latitude','Longitude','bdist','btime','btm','depthvar','sin','cluster')

write.table(botuse,"final_kmeanscluster_analysis.csv",sep=",",col.names = TRUE,row.names = FALSE)
