
#install.packages("dplyr")
library(ggplot2)
library(dplyr)
library(tidyr)

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

#dr1

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/NatGeo Crittercam Data/DR1")
getwd()

dr1location <- read.csv("DR1_speedfiltered_track.csv") 

#-------------------------------------------------------------------------------------------------------------------
head(dr1location)
glimpse(dr1location)
dim(dr1location)
summary(dr1location)
colnames(dr1location)
# [1] "Localtime" "Latitude"  "Longitude" "id"        "ok"   

# 1. dr1location: Distribution and relationships

# Scatter plot: Latitude vs Longitude (Track)
ggplot(dr1location, aes(x = Longitude, y = Latitude)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude")

#no accelerometer/magnetometer data 
#behavioral data across multiple files

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

#dr2

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/NatGeo Crittercam Data/DR2")
getwd()

dr2location <- read.csv("DR2_speedfiltered_track.csv") 

#-------------------------------------------------------------------------------------------------------------------
head(dr2location)
glimpse(dr2location)
dim(dr2location)
summary(dr2location)
colnames(dr2location)
# [1] "Localtime" "Latitude"  "Longitude" "id"        "ok"   

# 1. dr2location: Distribution and relationships

# Scatter plot: Latitude vs Longitude (Track)
ggplot(dr2location, aes(x = Longitude, y = Latitude)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude")

#no accelerometer/magnetometer data 
#behavioral data across multiple files

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

#LI1

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/NatGeo Crittercam Data/LI1")
getwd()

LI1location <- read.csv("LI1_speedfiltered_track.csv") 

#-------------------------------------------------------------------------------------------------------------------
head(LI1location)
glimpse(LI1location)
dim(LI1location)
summary(LI1location)
colnames(LI1location)
# [1] "Localtime" "Latitude"  "Longitude" "id"        "ok"  

# 1. LI1location: Distribution and relationships

# Scatter plot: Latitude vs Longitude (Track)
ggplot(LI1location, aes(x = Longitude, y = Latitude)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude")

#no accelerometer/magnetometer data 
#behavioral data across multiple files

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

#LI2

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/NatGeo Crittercam Data/LI2")
getwd()

LI2location <- read.csv("LI2_speedfiltered_track.csv") 

#-------------------------------------------------------------------------------------------------------------------
head(LI2location)
glimpse(LI2location)
dim(LI2location)
summary(LI2location)
colnames(LI2location)
# [1] "Localtime" "Latitude"  "Longitude" "id"        "ok"  

# 1. LI2location: Distribution and relationships

# Scatter plot: Latitude vs Longitude (Track)
ggplot(LI2location, aes(x = Longitude, y = Latitude)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude")

#no accelerometer/magnetometer data 
#behavioral data across multiple files

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

#LI3

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/NatGeo Crittercam Data/LI3")
getwd()

LI3location <- read.csv("LI3_speedfiltered_track.csv") 

#-------------------------------------------------------------------------------------------------------------------
head(LI3location)
glimpse(LI3location)
dim(LI3location)
summary(LI3location)
colnames(LI3location)
# [1] "Localtime" "Latitude"  "Longitude" "id"        "ok"  

# 1. LI3location: Distribution and relationships

# Scatter plot: Latitude vs Longitude (Track)
ggplot(LI3location, aes(x = Longitude, y = Latitude)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude")

#no accelerometer/magnetometer data 
#behavioral data across multiple files

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

#LW1

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/NatGeo Crittercam Data/LW1")
getwd()

LW1location <- read.csv("LW1_speedfiltered_track.csv") 

#-------------------------------------------------------------------------------------------------------------------
head(LW1location)
glimpse(LW1location)
dim(LW1location)
summary(LW1location)
colnames(LW1location)
# [1] "Localtime" "Latitude"  "Longitude" "id"        "ok"  

# 1. LW1location: Distribution and relationships

# Scatter plot: Latitude vs Longitude (Track)
ggplot(LW1location, aes(x = Longitude, y = Latitude)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude")

#no accelerometer/magnetometer data 
#behavioral data across multiple files

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

#LW2

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/NatGeo Crittercam Data/LW2")
getwd()

LW2location <- read.csv("LW2_speedfiltered_track.csv") 

#-------------------------------------------------------------------------------------------------------------------
head(LW2location)
glimpse(LW2location)
dim(LW2location)
summary(LW2location)
colnames(LW2location)
# [1] "Localtime" "Latitude"  "Longitude" "id"        "ok"  

# 1. LW2location: Distribution and relationships

# Scatter plot: Latitude vs Longitude (Track)
ggplot(LW2location, aes(x = Longitude, y = Latitude)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude")

#no accelerometer/magnetometer data 
#behavioral data across multiple files


#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

getwd()
setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/Olive Island Data/O1")

#OI1

o1location <- read.csv("o1_georeferenced_deadreckoned_track_1hz.csv") 
o1behaviour <- read.csv("o1_video_analysis.csv")

#-------------------------------------------------------------------------------------------------------------------
head(o1location)
glimpse(o1location)
dim(o1location)
summary(o1location)
colnames(o1location)
# [1] "DateTime"  "Distance"  "LatRad"    "LongRad"   "Latitude"  "Longitude"
#[7] "Depth"     "DRCalcSpd" "NewX"      "NewY"      "Bearing"   "index"  

# 1. o1location: Distribution and relationships

# Histogram of Distance
ggplot(o1location, aes(x = Distance)) +
  geom_histogram(bins = 50, fill = "skyblue", color = "black") +
  labs(title = "Distance Distribution", x = "Distance", y = "Count")

# Scatter plot: Latitude vs Longitude (Track)
ggplot(o1location, aes(x = Longitude, y = Latitude, color = Depth)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude", color = "Depth")

# Histogram of Depth
ggplot(o1location, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "lightgreen", color = "black") +
  labs(title = "Depth Distribution", x = "Depth", y = "Count")

#-------------------------------------------------------------------------------------------------------------------

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/Olive Island Data/O1/AccMag Files")
getwd()
o1acc <- read.csv("o1_timematched_accy_mag_depth.csv")

head(o1acc)
glimpse(o1acc)
dim(o1acc)
summary(o1acc)
colnames(o1acc)
#[1] "DateTime" "AccSurge" "AccSway"  "AccHeave" "MagSurge" "MagSway" 
#[7] "MagHeave" "Depth" 

# 2. sb7acc: Accelerometer and Depth distributions
# Sample for plotting large dataset
set.seed(42)
o1acc_sample <- o1acc %>% sample_n(min(50000, nrow(o1acc)))

# Histogram of AccHeave
ggplot(o1acc_sample, aes(x = AccHeave)) +
  geom_histogram(bins = 50, fill = "orange", color = "black") +
  labs(title = "AccHeave Distribution", x = "AccHeave", y = "Count")

# Depth histogram from sb7acc
ggplot(o1acc_sample, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "purple", color = "black") +
  labs(title = "Depth Distribution (Accelerometer)", x = "Depth", y = "Count")

# Sample 5,000 rows for plotting
o1acc_sample <- o1acc %>% sample_n(min(5000, nrow(o1acc)))

# Ensure columns are numeric
o1acc_sample <- o1acc_sample %>%
  mutate(
    AccSurge = as.numeric(AccSurge),
    AccSway = as.numeric(AccSway),
    AccHeave = as.numeric(AccHeave)
  )

# Pivot longer for boxplot
o1acc_long <- o1acc_sample %>%
  select(AccSurge, AccSway, AccHeave) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Axis", values_to = "Value")

# Boxplot for AccSurge, AccSway, AccHeave
ggplot(o1acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis (Sampled)", x = "Axis", y = "Value")


#-------------------------------------------------------------------------------------------------------------------
head(o1behaviour)
glimpse(o1behaviour)
dim(o1behaviour)
summary(o1behaviour)
colnames(o1behaviour)
# [1] "timestamp" "datetime"  "vidnumber" "behaviour" "category"  "mod1"     
#[7] "mod2"      "mod3"      "comment"   "status"    "fileid"  

# 3. o1behaviour: Categorical distributions
# Bar plot: behaviour count
ggplot(o1behaviour, aes(x = behaviour)) +
  geom_bar(fill = "coral", color = "black") +
  labs(title = "Behaviour Counts", x = "Behaviour", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bar plot: category count
ggplot(o1behaviour, aes(x = category)) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(title = "Category Counts", x = "Category", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Time series: behaviours over time (optional)
ggplot(o1behaviour, aes(x = timestamp)) +
  geom_histogram(bins = 50, fill = "gray", color = "black") +
  labs(title = "Behaviour Annotations Over Time", x = "Time", y = "Count") 

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------

getwd()
setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/Olive Island Data/O2")

#OI2

O2location <- read.csv("O2_georeferenced_deadreckoned_track_1hz.csv") 
O2behaviour <- read.csv("O2_video_analysis.csv")

#-------------------------------------------------------------------------------------------------------------------
head(O2location)
glimpse(O2location)
dim(O2location)
summary(O2location)
colnames(O2location)
# [1] "DateTime"  "Longitude" "Latitude"  "Depth"   

# 1. O2location: Distribution and relationships

# Histogram of Distance
#ggplot(O2location, aes(x = Distance)) +
#  geom_histogram(bins = 50, fill = "skyblue", color = "black") +
#  labs(title = "Distance Distribution", x = "Distance", y = "Count")

# Scatter plot: Latitude vs Longitude (Track)
ggplot(O2location, aes(x = Longitude, y = Latitude, color = Depth)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude", color = "Depth")

# Histogram of Depth
ggplot(O2location, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "lightgreen", color = "black") +
  labs(title = "Depth Distribution", x = "Depth", y = "Count")

#-------------------------------------------------------------------------------------------------------------------

setwd("/Users/rubyelizabethfox/Dropbox/N.Angelakis PhD/Olive Island Data/O2/AccMag File")
getwd()
O2acc <- read.csv("o2_timematched_accy_mag_depth.csv")

head(O2acc)
glimpse(O2acc)
dim(O2acc)
summary(O2acc)
colnames(O2acc)
#[1] "AccSurge1" "AccSway1"  "AccHeave1" "MagSurge1" "MagSway1"  "MagHeave1"
#[7] "Depth"     "DateTime"  "AccSurge"  "AccSway"   "AccHeave"  "MagSurge" 
#[13] "MagSway"   "MagHeave" 

# 2. sb7acc: Accelerometer and Depth distributions
# Sample for plotting large dataset
set.seed(42)
O2acc_sample <- O2acc %>% sample_n(min(50000, nrow(O2acc)))

# Histogram of AccHeave
ggplot(O2acc_sample, aes(x = AccHeave)) +
  geom_histogram(bins = 50, fill = "orange", color = "black") +
  labs(title = "AccHeave Distribution", x = "AccHeave", y = "Count")

# Depth histogram from sb7acc
ggplot(O2acc_sample, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "purple", color = "black") +
  labs(title = "Depth Distribution (Accelerometer)", x = "Depth", y = "Count")

# Sample 5,000 rows for plotting
O2acc_sample <- O2acc %>% sample_n(min(5000, nrow(O2acc)))

# Ensure columns are numeric
O2acc_sample <- O2acc_sample %>%
  mutate(
    AccSurge = as.numeric(AccSurge),
    AccSway = as.numeric(AccSway),
    AccHeave = as.numeric(AccHeave)
  )

# Pivot longer for boxplot
O2acc_long <- O2acc_sample %>%
  select(AccSurge, AccSway, AccHeave) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Axis", values_to = "Value")

# Boxplot for AccSurge, AccSway, AccHeave
ggplot(O2acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis (Sampled)", x = "Axis", y = "Value")


#-------------------------------------------------------------------------------------------------------------------
head(O2behaviour)
glimpse(O2behaviour)
dim(O2behaviour)
summary(O2behaviour)
colnames(O2behaviour)
# [1] "timestamp" "datetime"  "vidnumber" "behaviour" "category"  "mod1"     
#[7] "mod2"      "mod3"      "comment"   "status"    "fileid" 

# 3. O2behaviour: Categorical distributions
# Bar plot: behaviour count
ggplot(O2behaviour, aes(x = behaviour)) +
  geom_bar(fill = "coral", color = "black") +
  labs(title = "Behaviour Counts", x = "Behaviour", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bar plot: category count
ggplot(O2behaviour, aes(x = category)) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(title = "Category Counts", x = "Category", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Time series: behaviours over time (optional)
ggplot(O2behaviour, aes(x = timestamp)) +
  geom_histogram(bins = 50, fill = "gray", color = "black") +
  labs(title = "Behaviour Annotations Over Time", x = "Time", y = "Count") 

#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------

getwd()
setwd("/Users/rubyelizabethfox/Desktop/OneDrive - University of Tasmania/Ruby Fox Honours/Data/Data/Data")

#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------

#SEAL 1

sb1location <- read.csv("sb1_georeferenced_deadreckoned_track.csv") 
sb1acc <- read.csv("sb1_timematched_accy_mag_depth.csv")
sb1behaviour <- read.csv("sb1_masterfile.csv")
#Chasing, Flipping, Pelagic ambush, Probing, Sit-and-wait 

#-------------------------------------------------------------------------------------------------------------------
head(sb1location)
glimpse(sb1location)
dim(sb1location)
summary(sb1location)
colnames(sb1location)
#[1] "DateTime"  "Distance"  "Latitude"  "Longitude" "Depth"     "DRCalcSpd"

# 1. sb1location: Distribution and relationships
# Histogram of Distance
ggplot(sb1location, aes(x = Distance)) +
  geom_histogram(bins = 50, fill = "skyblue", color = "black") +
  labs(title = "Distance Distribution", x = "Distance", y = "Count")

# Scatter plot: Latitude vs Longitude (Track)
ggplot(sb1location, aes(x = Longitude, y = Latitude, color = Depth)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude", color = "Depth")

# Histogram of Depth
ggplot(sb1location, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "lightgreen", color = "black") +
  labs(title = "Depth Distribution", x = "Depth", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
head(sb1acc)
glimpse(sb1acc)
dim(sb1acc)
summary(sb1acc)
colnames(sb1acc)
#[1] "DateTime" "AccSurge" "AccSway"  "AccHeave" "MagSurge" "MagSway"  "MagHeave"
#[8] "Depth" 

# 2. sb1acc: Accelerometer and Depth distributions
# Sample for plotting large dataset
set.seed(42)
sb1acc_sample <- sb1acc %>% sample_n(min(50000, nrow(sb1acc)))

# Histogram of AccHeave
ggplot(sb1acc_sample, aes(x = AccHeave)) +
  geom_histogram(bins = 50, fill = "orange", color = "black") +
  labs(title = "AccHeave Distribution", x = "AccHeave", y = "Count")

# Depth histogram from sb1acc
ggplot(sb1acc_sample, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "purple", color = "black") +
  labs(title = "Depth Distribution (Accelerometer)", x = "Depth", y = "Count")

# Sample 5,000 rows for plotting
sb1acc_sample <- sb1acc %>% sample_n(min(5000, nrow(sb1acc)))

# Ensure columns are numeric
sb1acc_sample <- sb1acc_sample %>%
  mutate(
    AccSurge = as.numeric(AccSurge),
    AccSway = as.numeric(AccSway),
    AccHeave = as.numeric(AccHeave)
  )

# Pivot longer for boxplot
sb1acc_long <- sb1acc_sample %>%
  select(AccSurge, AccSway, AccHeave) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Axis", values_to = "Value")

# Boxplot for AccSurge, AccSway, AccHeave
ggplot(sb1acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis (Sampled)", x = "Axis", y = "Value")


#-------------------------------------------------------------------------------------------------------------------
head(sb1behaviour)
glimpse(sb1behaviour)
dim(sb1behaviour)
summary(sb1behaviour)
colnames(sb1behaviour)
# [1] [1] "timestamp" "vidfiles"  "behaviour" "category"  "mod1"      "comment"  
#[7] "status"  

# 1. sb1behaviour: Categorical distributions
# Bar plot: behaviour count
ggplot(sb1behaviour, aes(x = behaviour)) +
  geom_bar(fill = "coral", color = "black") +
  labs(title = "Behaviour Counts", x = "Behaviour", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bar plot: category count
ggplot(sb1behaviour, aes(x = category)) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(title = "Category Counts", x = "Category", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Time series: behaviours over time (optional)
ggplot(sb1behaviour, aes(x = timestamp)) +
  geom_histogram(bins = 50, fill = "gray", color = "black") +
  labs(title = "Behaviour Annotations Over Time", x = "Timestamp", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------

#SEAL 3
sb3location <- read.csv("sb3_georeferenced_deadreckoned_track.csv") #doesnt like this line
sb3acc <- read.csv("sb3_timematched_accy_mag_depth.csv")
#sb3behaviour <- read.csv("sb3_masterfile.csv")
#Chasing, Flipping, Pelagic ambush, Probing, Sit-and-wait 

#-------------------------------------------------------------------------------------------------------------------
head(sb3location)
glimpse(sb3location)
dim(sb3location)
summary(sb3location)
colnames(sb3location)
#[1] "DateTime"  "Distance"  "Latitude"  "Longitude" "Depth"     "DRCalcSpd"

# 1. sb3location: Distribution and relationships
# Histogram of Distance
ggplot(sb3location, aes(x = Distance)) +
  geom_histogram(bins = 50, fill = "skyblue", color = "black") +
  labs(title = "Distance Distribution", x = "Distance", y = "Count")

# Scatter plot: Latitude vs Longitude (Track)
ggplot(sb3location, aes(x = Longitude, y = Latitude, color = Depth)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude", color = "Depth")

# Histogram of Depth
ggplot(sb3location, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "lightgreen", color = "black") +
  labs(title = "Depth Distribution", x = "Depth", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
head(sb3acc)
glimpse(sb3acc)
dim(sb3acc)
summary(sb3acc)
colnames(sb3acc)
#[1] "DateTime" "AccSurge" "AccSway"  "AccHeave" "MagSurge" "MagSway"  "MagHeave" "Depth" 

# 2. sb3acc: Accelerometer and Depth distributions
# Sample for plotting large dataset
set.seed(42)
sb3acc_sample <- sb3acc %>% sample_n(min(50000, nrow(sb3acc)))

# Histogram of AccHeave
ggplot(sb3acc_sample, aes(x = AccHeave)) +
  geom_histogram(bins = 50, fill = "orange", color = "black") +
  labs(title = "AccHeave Distribution", x = "AccHeave", y = "Count")

ggplot(sb3acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis", x = "Axis", y = "Value")

# Depth histogram from sb3acc
ggplot(sb3acc_sample, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "purple", color = "black") +
  labs(title = "Depth Distribution (Accelerometer)", x = "Depth", y = "Count")

# Sample 5,000 rows for plotting
sb3acc_sample <- sb3acc %>% sample_n(min(5000, nrow(sb3acc)))

# Ensure columns are numeric
sb3acc_sample <- sb3acc_sample %>%
  mutate(
    AccSurge = as.numeric(AccSurge),
    AccSway = as.numeric(AccSway),
    AccHeave = as.numeric(AccHeave)
  )

# Pivot longer for boxplot
sb3acc_long <- sb3acc_sample %>%
  select(AccSurge, AccSway, AccHeave) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Axis", values_to = "Value")

# Boxplot for AccSurge, AccSway, AccHeave
ggplot(sb3acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis (Sampled)", x = "Axis", y = "Value")


#-------------------------------------------------------------------------------------------------------------------
head(sb3behaviour)
glimpse(sb3behaviour)
dim(sb3behaviour)
summary(sb3behaviour)
colnames(sb3behaviour)
# [1] "timestamp" "datetime"  "vidnumber" "behaviour" "category"  "mod1"      "mod2"      "mod3"      "comment"  
#[10] "status"    "fileid"  

# 3. sb3behaviour: Categorical distributions
# Bar plot: behaviour count
ggplot(sb3behaviour, aes(x = behaviour)) +
  geom_bar(fill = "coral", color = "black") +
  labs(title = "Behaviour Counts", x = "Behaviour", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bar plot: category count
ggplot(sb3behaviour, aes(x = category)) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(title = "Category Counts", x = "Category", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Time series: behaviours over time (optional)
ggplot(sb3behaviour, aes(x = timestamp)) +
  geom_histogram(bins = 50, fill = "gray", color = "black") +
  labs(title = "Behaviour Annotations Over Time", x = "Timestamp", y = "Count")


#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------

#SEAL 7
sb7location <- read.csv("sb7_georeferenced_deadreckoned_track_1hz.csv")
sb7acc <- read.csv("sb7_timematched_accy_mag_depth.csv")
sb7behaviour <- read.csv("sb7_masterfile.csv")
#Chasing, Flipping, Pelagic ambush, Probing, Sit-and-wait 

#-------------------------------------------------------------------------------------------------------------------
head(sb7location)
glimpse(sb7location)
dim(sb7location)
summary(sb7location)
colnames(sb7location)
#[1] "DateTime"  "Distance"  "Latitude"  "Longitude" "Depth"     "DRCalcSpd"

# 1. sb7location: Distribution and relationships
# Histogram of Distance
ggplot(sb7location, aes(x = Distance)) +
  geom_histogram(bins = 50, fill = "skyblue", color = "black") +
  labs(title = "Distance Distribution", x = "Distance", y = "Count")

# Scatter plot: Latitude vs Longitude (Track)
ggplot(sb7location, aes(x = Longitude, y = Latitude, color = Depth)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude", color = "Depth")

# Histogram of Depth
ggplot(sb7location, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "lightgreen", color = "black") +
  labs(title = "Depth Distribution", x = "Depth", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
head(sb7acc)
glimpse(sb7acc)
dim(sb7acc)
summary(sb7acc)
colnames(sb7acc)
#[1] "DateTime" "AccSurge" "AccSway"  "AccHeave" "MagSurge" "MagSway"  "MagHeave" "Depth" 

# 2. sb7acc: Accelerometer and Depth distributions
# Sample for plotting large dataset
set.seed(42)
sb7acc_sample <- sb7acc %>% sample_n(min(50000, nrow(sb7acc)))

# Histogram of AccHeave
ggplot(sb7acc_sample, aes(x = AccHeave)) +
  geom_histogram(bins = 50, fill = "orange", color = "black") +
  labs(title = "AccHeave Distribution", x = "AccHeave", y = "Count")

ggplot(sb7acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis", x = "Axis", y = "Value")

# Depth histogram from sb7acc
ggplot(sb7acc_sample, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "purple", color = "black") +
  labs(title = "Depth Distribution (Accelerometer)", x = "Depth", y = "Count")

# Sample 5,000 rows for plotting
sb7acc_sample <- sb7acc %>% sample_n(min(5000, nrow(sb7acc)))

# Ensure columns are numeric
sb7acc_sample <- sb7acc_sample %>%
  mutate(
    AccSurge = as.numeric(AccSurge),
    AccSway = as.numeric(AccSway),
    AccHeave = as.numeric(AccHeave)
  )

# Pivot longer for boxplot
sb7acc_long <- sb7acc_sample %>%
  select(AccSurge, AccSway, AccHeave) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Axis", values_to = "Value")

# Boxplot for AccSurge, AccSway, AccHeave
ggplot(sb7acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis (Sampled)", x = "Axis", y = "Value")


#-------------------------------------------------------------------------------------------------------------------
head(sb7behaviour)
glimpse(sb7behaviour)
dim(sb7behaviour)
summary(sb7behaviour)
colnames(sb7behaviour)
# [1] "timestamp" "datetime"  "vidnumber" "behaviour" "category"  "mod1"      "mod2"      "mod3"      "comment"  
#[10] "status"    "fileid"  

# 3. sb7behaviour: Categorical distributions
# Bar plot: behaviour count
ggplot(sb7behaviour, aes(x = behaviour)) +
  geom_bar(fill = "coral", color = "black") +
  labs(title = "Behaviour Counts", x = "Behaviour", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bar plot: category count
ggplot(sb7behaviour, aes(x = category)) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(title = "Category Counts", x = "Category", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Time series: behaviours over time (optional)
ggplot(sb7behaviour, aes(x = timestamp)) +
  geom_histogram(bins = 50, fill = "gray", color = "black") +
  labs(title = "Behaviour Annotations Over Time", x = "Timestamp", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------

#SEAL 8

sb8location <- read.csv("sb8_georeferenced_deadreckoned_track_1hz.csv")
sb8acc <- read.csv("sb8_timematched_accy_mag_depth.csv")
sb8behaviour <- read.csv("sb8_masterfile.csv")
#Chasing, Flipping, Pelagic ambush, Probing, Sit-and-wait 

#-------------------------------------------------------------------------------------------------------------------
head(sb8location)
glimpse(sb8location)
dim(sb8location)
summary(sb8location)
colnames(sb8location)
#[1] "DateTime"  "Longitude" "Latitude"  "Depth"   

# 1. sb7location: Distribution and relationships

# Scatter plot: Latitude vs Longitude (Track)
ggplot(sb8location, aes(x = Longitude, y = Latitude, color = Depth)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude", color = "Depth")

# Histogram of Depth
ggplot(sb8location, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "lightgreen", color = "black") +
  labs(title = "Depth Distribution", x = "Depth", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
head(sb8acc)
glimpse(sb8acc)
dim(sb8acc)
summary(sb8acc)
colnames(sb8acc)
#[1] "Depth"    "DateTime" "AccSurge" "AccSway"  "AccHeave" "MagSurge" "MagSway" 
#[8] "MagHeave"

# 2. sb7acc: Accelerometer and Depth distributions
# Sample for plotting large dataset
set.seed(42)
sb8acc_sample <- sb8acc %>% sample_n(min(50000, nrow(sb8acc)))

# Histogram of AccHeave
ggplot(sb8acc_sample, aes(x = AccHeave)) +
  geom_histogram(bins = 50, fill = "orange", color = "black") +
  labs(title = "AccHeave Distribution", x = "AccHeave", y = "Count")

# Depth histogram from sb7acc
ggplot(sb8acc_sample, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "purple", color = "black") +
  labs(title = "Depth Distribution (Accelerometer)", x = "Depth", y = "Count")

# Sample 5,000 rows for plotting
sb8acc_sample <- sb8acc %>% sample_n(min(5000, nrow(sb8acc)))

# Ensure columns are numeric
sb8acc_sample <- sb8acc_sample %>%
  mutate(
    AccSurge = as.numeric(AccSurge),
    AccSway = as.numeric(AccSway),
    AccHeave = as.numeric(AccHeave)
  )

# Pivot longer for boxplot
sb8acc_long <- sb8acc_sample %>%
  select(AccSurge, AccSway, AccHeave) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Axis", values_to = "Value")

# Boxplot for AccSurge, AccSway, AccHeave
ggplot(sb7acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis (Sampled)", x = "Axis", y = "Value")


#-------------------------------------------------------------------------------------------------------------------
head(sb8behaviour)
glimpse(sb8behaviour)
dim(sb8behaviour)
summary(sb8behaviour)
colnames(sb8behaviour)
#  [1] "Time"                "datetime"            "vidnumber"          
#[4] "Behavior"            "Behavioral.category" "Modifier.1"         
#[7] "Modifier.2"          "Modifier.3"          "Comment"            
#[10] "Status"              "fileid"    

# 3. sb7behaviour: Categorical distributions
# Bar plot: behaviour count
ggplot(sb8behaviour, aes(x = Behavior)) +
  geom_bar(fill = "coral", color = "black") +
  labs(title = "Behaviour Counts", x = "Behaviour", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bar plot: category count
ggplot(sb8behaviour, aes(x = Behavioral.category)) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(title = "Category Counts", x = "Category", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Time series: behaviours over time (optional)
ggplot(sb8behaviour, aes(x = Time)) +
  geom_histogram(bins = 50, fill = "gray", color = "black") +
  labs(title = "Behaviour Annotations Over Time", x = "Time", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------

#SEAL 9

sb9location <- read.csv("sb9_georeferenced_deadreckoned_track_1hz.csv")
sb9acc <- read.csv("sb9_timematched_accy_mag_depth.csv")
sb9behaviour <- read.csv("sb9_masterfile.csv")
#Chasing, Flipping, Pelagic ambush, Probing, Sit-and-wait 

#-------------------------------------------------------------------------------------------------------------------
head(sb9location)
glimpse(sb9location)
dim(sb9location)
summary(sb9location)
colnames(sb9location)
#[1] "DateTime"  "Distance"  "LatRad"    "LongRad"   "Latitude"  "Longitude"
#[7] "Depth"     "DRCalcSpd" "NewX"      "NewY"      "Bearing"   "index"    

# 1. sb9location: Distribution and relationships

# Histogram of Distance
ggplot(sb9location, aes(x = Distance)) +
  geom_histogram(bins = 50, fill = "skyblue", color = "black") +
  labs(title = "Distance Distribution", x = "Distance", y = "Count")

# Scatter plot: Latitude vs Longitude (Track)
ggplot(sb9location, aes(x = Longitude, y = Latitude, color = Depth)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude", color = "Depth")

# Histogram of Depth
ggplot(sb9location, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "lightgreen", color = "black") +
  labs(title = "Depth Distribution", x = "Depth", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
head(sb9acc)
glimpse(sb9acc)
dim(sb9acc)
summary(sb9acc)
colnames(sb9acc)
#[1] "DateTime" "AccSurge" "AccSway"  "AccHeave" "MagSurge" "MagSway"  "MagHeave"
#[8] "Depth" 

# 2. sb7acc: Accelerometer and Depth distributions
# Sample for plotting large dataset
set.seed(42)
sb9acc_sample <- sb9acc %>% sample_n(min(50000, nrow(sb9acc)))

# Histogram of AccHeave
ggplot(sb9acc_sample, aes(x = AccHeave)) +
  geom_histogram(bins = 50, fill = "orange", color = "black") +
  labs(title = "AccHeave Distribution", x = "AccHeave", y = "Count")

# Depth histogram from sb7acc
ggplot(sb9acc_sample, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "purple", color = "black") +
  labs(title = "Depth Distribution (Accelerometer)", x = "Depth", y = "Count")

# Sample 5,000 rows for plotting
sb9acc_sample <- sb9acc %>% sample_n(min(5000, nrow(sb9acc)))

# Ensure columns are numeric
sb9acc_sample <- sb9acc_sample %>%
  mutate(
    AccSurge = as.numeric(AccSurge),
    AccSway = as.numeric(AccSway),
    AccHeave = as.numeric(AccHeave)
  )

# Pivot longer for boxplot
sb9acc_long <- sb9acc_sample %>%
  select(AccSurge, AccSway, AccHeave) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Axis", values_to = "Value")

# Boxplot for AccSurge, AccSway, AccHeave
ggplot(sb9acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis (Sampled)", x = "Axis", y = "Value")


#-------------------------------------------------------------------------------------------------------------------
head(sb9behaviour)
glimpse(sb9behaviour)
dim(sb9behaviour)
summary(sb9behaviour)
colnames(sb9behaviour)
# [1] "timestamp" "datetime"  "vidnumber" "behaviour" "category"  "mod1"     
#[7] "mod2"      "mod3"      "comment"   "status"    "fileid"    

# 3. sb9behaviour: Categorical distributions
# Bar plot: behaviour count
ggplot(sb9behaviour, aes(x = behaviour)) +
  geom_bar(fill = "coral", color = "black") +
  labs(title = "Behaviour Counts", x = "Behaviour", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bar plot: category count
ggplot(sb9behaviour, aes(x = category)) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(title = "Category Counts", x = "Category", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Time series: behaviours over time (optional)
ggplot(sb9behaviour, aes(x = timestamp)) +
  geom_histogram(bins = 50, fill = "gray", color = "black") +
  labs(title = "Behaviour Annotations Over Time", x = "Time", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------
#-------------------------------------------------------------------------------------------------------------------

#SEAL 10

sb10location <- read.csv("sb10_georeferenced_deadreckoned_track_1hz.csv")
sb10acc <- read.csv("sb10_timematched_accy_mag_depth.csv")
sb10behaviour <- read.csv("sb10_masterfile.csv")
#Chasing, Flipping, Pelagic ambush, Probing, Sit-and-wait 

#-------------------------------------------------------------------------------------------------------------------
head(sb10location)
glimpse(sb10location)
dim(sb10location)
summary(sb10location)
colnames(sb10location)
#[1] "DateTime"  "Distance"  "LatRad"    "LongRad"   "Latitude"  "Longitude"
#[7] "Depth"     "DRCalcSpd" "NewX"      "NewY"      "Bearing"   "index"  

# 1. sb10location: Distribution and relationships

# Histogram of Distance
ggplot(sb10location, aes(x = Distance)) +
  geom_histogram(bins = 50, fill = "skyblue", color = "black") +
  labs(title = "Distance Distribution", x = "Distance", y = "Count")

# Scatter plot: Latitude vs Longitude (Track)
ggplot(sb10location, aes(x = Longitude, y = Latitude, color = Depth)) +
  geom_point(alpha = 0.5) +
  labs(title = "Track: Latitude vs Longitude", x = "Longitude", y = "Latitude", color = "Depth")

# Histogram of Depth
ggplot(sb10location, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "lightgreen", color = "black") +
  labs(title = "Depth Distribution", x = "Depth", y = "Count")

#-------------------------------------------------------------------------------------------------------------------
head(sb10acc)
glimpse(sb10acc)
dim(sb10acc)
summary(sb10acc)
colnames(sb10acc)
#[1] "Depth"    "DateTime" "AccSurge" "AccSway"  "AccHeave" "MagSurge" "MagSway" 
#[8] "MagHeave"

# 2. sb7acc: Accelerometer and Depth distributions
# Sample for plotting large dataset
set.seed(42)
sb10acc_sample <- sb10acc %>% sample_n(min(50000, nrow(sb10acc)))

# Histogram of AccHeave
ggplot(sb10acc_sample, aes(x = AccHeave)) +
  geom_histogram(bins = 50, fill = "orange", color = "black") +
  labs(title = "AccHeave Distribution", x = "AccHeave", y = "Count")

# Depth histogram from sb7acc
ggplot(sb10acc_sample, aes(x = Depth)) +
  geom_histogram(bins = 50, fill = "purple", color = "black") +
  labs(title = "Depth Distribution (Accelerometer)", x = "Depth", y = "Count")

# Sample 5,000 rows for plotting
sb10acc_sample <- sb10acc %>% sample_n(min(5000, nrow(sb10acc)))

# Ensure columns are numeric
sb10acc_sample <- sb10acc_sample %>%
  mutate(
    AccSurge = as.numeric(AccSurge),
    AccSway = as.numeric(AccSway),
    AccHeave = as.numeric(AccHeave)
  )

# Pivot longer for boxplot
sb10acc_long <- sb10acc_sample %>%
  select(AccSurge, AccSway, AccHeave) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Axis", values_to = "Value")

# Boxplot for AccSurge, AccSway, AccHeave
ggplot(sb10acc_long, aes(x = Axis, y = Value, fill = Axis)) +
  geom_boxplot() +
  labs(title = "Acceleration by Axis (Sampled)", x = "Axis", y = "Value")


#-------------------------------------------------------------------------------------------------------------------
head(sb10behaviour)
glimpse(sb10behaviour)
dim(sb10behaviour)
summary(sb10behaviour)
colnames(sb10behaviour)
# [1] "timestamp" "datetime"  "vidnumber" "behaviour" "category"  "mod1"     
#[7] "mod2"      "mod3"      "comment"   "status"    "fileid"    

# 3. sb10behaviour: Categorical distributions
# Bar plot: behaviour count
ggplot(sb10behaviour, aes(x = behaviour)) +
  geom_bar(fill = "coral", color = "black") +
  labs(title = "Behaviour Counts", x = "Behaviour", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bar plot: category count
ggplot(sb10behaviour, aes(x = category)) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(title = "Category Counts", x = "Category", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Time series: behaviours over time (optional)
ggplot(sb10behaviour, aes(x = timestamp)) +
  geom_histogram(bins = 50, fill = "gray", color = "black") +
  labs(title = "Behaviour Annotations Over Time", x = "Time", y = "Count")

#--------------------------------------------------------------------------
#--------------------------------------------------------------------------
#--------------------------------------------------------------------------









