
library(tidyverse)
library(reshape)
library(lubridate)
library(nlme)


################################# MACROALGAE #################################################
remove(list = ls()) #  removes all objects from the current workspace (R memory)

Macro <- read_csv("Data/Macro.csv")
######nach Arten aufteilen
Cau<-Macro[c(1,2,3,4,5,6,7,8,9),]
Pey<-Macro[c(10,11,12,13,14,15,16,17,18),]

############only Peysonnelia
######insert date and remove Pömpel weight
Pey$'20210416'<-Pey$wet_weight_1 - Pey$wet_weight_p
Pey$'20210521'<-Pey$wet_weight_2 - Pey$wet_weight_p
Pey$'20210609'<-Pey$wet_weight_3 - Pey$wet_weight_p

########remove unused columns
Pey_new<-Pey[c(1,16,17,18)]


########### use melt function 
Pey_new <- as.data.frame(Pey_new)
Pey_melt <-reshape::melt(Pey_new)
Pey_melt <- dplyr::rename(Pey_melt, date = variable)
Pey_melt$date <- ymd(Pey_melt$date)
rm(Pey, Pey_new)

######### Caulerpa
#########remove weight of nut screw
Cau$'20210416'<-Cau$wet_weight_1 - Cau$wet_weight_p
Cau$'20210430'<-Cau$wet_weight_1_2 - Cau$wet_weight_p
Cau$'20210502'<-Cau$wet_weight_1_3 - Cau$wet_weight_p
Cau$'20210517'<-Cau$wet_weight_1_4 - Cau$wet_weight_p
Cau$'20210521'<-Cau$wet_weight_2 - Cau$wet_weight_p
Cau$'20210609'<-Cau$wet_weight_3 - Cau$wet_weight_p

# Delete unnecessary objects
########Tables for the individual fragments (1, 2, 3) renewed doing the experiment
# Cau special, because three different sets of fragments are used
# Change CauA1 to Cau2A1 from the 02.05.2021 onwards
# Again new Cau fragments are used from the 18.05.2021 onwards = Cau3A1

Cau1<-Cau[c(1,16,17)]
Cau2<-Cau[c(1,18,19)]
Cau3<-Cau[c(1,20,21)]

########melt function für alle 3 Cau Tabellen
Cau1 <- as.data.frame(Cau1)
Cau1_melt<-reshape::melt(Cau1)

Cau2 <- as.data.frame(Cau2)
Cau2_melt<-reshape::melt(Cau2)

Cau3 <- as.data.frame(Cau3)
Cau3_melt<-reshape::melt(Cau3)

rm(Cau, Macro, Cau1, Cau2, Cau3)

# Give different Cau fragments different ID to match with the rest of the data in script 'Preparation_Data'
Cau2_melt$Coral_ID <- gsub("Cau", "Cau2", Cau2_melt$Coral_ID)

Cau3_melt$Coral_ID <- gsub("Cau", "Cau3", Cau3_melt$Coral_ID)

# rename variable and set date
Cau1_melt <- dplyr::rename(Cau1_melt, date = variable)
Cau1_melt$date <- ymd(Cau1_melt$date)
Cau2_melt <- dplyr::rename(Cau2_melt, date = variable)
Cau2_melt$date <- ymd(Cau2_melt$date)
Cau3_melt <- dplyr::rename(Cau3_melt, date = variable)
Cau3_melt$date <- ymd(Cau3_melt$date)



############# PEYSONELLIA

ggplot(data=Pey_melt, aes(x=date, y=value, color=Coral_ID)) +
  geom_point() +
  labs(x = "Date", y = "Wetweight (g)") + 
  geom_smooth(method = "lm", se = FALSE, size = 0.5)


###### get Experiment dates and calculate wet weight per day
Data <- read.csv(file = "Data/Raw_Photosynthesis_Respiration_final_20210630.csv", fileEncoding="UTF-8-BOM")
Data_sub <- Data %>% select(date, fragment_ID, Species)

# get only rows where Pey is included (single and mix) and use only the dates 
Data_Pey <- subset(Data_sub, grepl("Pey", Data_sub$fragment_ID))
Data_Pey_date <- unique(Data_Pey$date)

# Create list of Pey ID and cross all Pey with a date
Coral_ID <- as.factor(c("PeyA1", "PeyA2", "PeyA3", "PeyB1", "PeyB2","PeyB3", "PeyC1", "PeyC2", "PeyC3"))
Pey_wet <- cross_df(list(date = Data_Pey_date, Coral_ID = Coral_ID))
Pey_wet$date <- ymd(Pey_wet$date)

rm(Data, Data_sub, Data_Pey, Data_Pey_date)

# Get linear model per Coral_ID & predict wet weight based on lm
LM_Pey <- lmList(value ~ date | Coral_ID, data= Pey_melt)
Pey_wet$Wetweight <- predict(LM_Pey, Pey_wet)

# get R2
Coral_ID <- data.frame(Coral_ID)
Coral_ID$rsquare_wet <- summary(LM_Pey)$r.squared
Pey_wet_comp <- full_join(Pey_wet, Coral_ID, by = "Coral_ID")

# Pey R2 all above 0.93 -> looks good
Coral_ID

# write csv file with predicted wet weight and R2
write.csv(Pey_wet_comp, file = "Data/Pey_predicted_wetweight.csv")

rm(Pey_wet, Coral_ID)




######### CAULERPA ################
ggplot(data=Cau1_melt, aes(x=date, y=value, color=Coral_ID)) +
  geom_point() +
  labs(x = "Date", y = "Wetweight (g)") + 
  geom_smooth(method = "lm", se = FALSE, size = 0.5)

ggplot(data=Cau2_melt, aes(x=date, y=value, color=Coral_ID)) +
  geom_point() +
  labs(x = "Date", y = "Wetweight (g)") + 
  geom_smooth(method = "lm", se = FALSE, size = 0.5)

ggplot(data=Cau3_melt, aes(x=date, y=value, color=Coral_ID)) +
  geom_point() +
  labs(x = "Date", y = "Wetweight (g)") + 
  geom_smooth(method = "lm", se = FALSE, size = 0.5)


###### get Experiment dates and calculate wet weight per day
Data <- read.csv(file = "Data/Raw_Photosynthesis_Respiration_final_20210630.csv", fileEncoding="UTF-8-BOM")
Data_sub <- Data %>% select(date, fragment_ID, Species)

# get only rows where Cau is included (single and mix) and use only the dates 
Data_Cau <- subset(Data_sub, grepl("Cau", Data_sub$fragment_ID))
Data_Cau_date <- unique(Data_Cau$date)

Data_Cau_date <- data.frame(ymd(Data_Cau_date))
Data_Cau_date <- Data_Cau_date %>% dplyr::rename(date = 'ymd.Data_Cau_date.')

# Take timeframe for each Cau fragment seperatly
Data_Cau_first <- Data_Cau_date %>% subset(date < "2021-05-02")

Data_Cau_second <- Data_Cau_date %>% subset(date >= "2021-05-02" & date < "2021-05-18")

Data_Cau_third <- Data_Cau_date %>% subset(date >= "2021-05-18")

# Create list of Cau ID and cross all Cau with a date
Coral1_ID <- as.factor(c("CauA1", "CauA2", "CauA4", "CauB1", "CauB2","CauB4", "CauC1", "CauC2", "CauC3"))
Coral2_ID <- as.factor(c("Cau2A1", "Cau2A2", "Cau2A4", "Cau2B1", "Cau2B2","Cau2B4", "Cau2C1", "Cau2C2", "Cau2C3"))
Coral3_ID <- as.factor(c("Cau3A1", "Cau3A2", "Cau3A4", "Cau3B1", "Cau3B2","Cau3B4", "Cau3C1", "Cau3C2", "Cau3C3" ))

# Date does not work with cross_df, therefore make them character and then date again

Data_Cau_first <- Data_Cau_first$date
Data_Cau_first <- as.character(Data_Cau_first)

Data_Cau_second <- Data_Cau_second$date
Data_Cau_second <- as.character(Data_Cau_second)

Data_Cau_third <- Data_Cau_third$date
Data_Cau_third <- as.character(Data_Cau_third)


Cau1_wet <- cross_df(list(date = Data_Cau_first, Coral_ID = Coral1_ID))
Cau1_wet$date <- ymd(Cau1_wet$date)

Cau2_wet <- cross_df(list(date = Data_Cau_second, Coral_ID = Coral2_ID))
Cau2_wet$date <- ymd(Cau2_wet$date)

Cau3_wet <- cross_df(list(date = Data_Cau_third, Coral_ID = Coral3_ID))
Cau3_wet$date <- ymd(Cau3_wet$date)

rm(Data, Data_sub, Data_Cau, Data_Cau_date)

# Get linear model per Coral_ID & predict wet weight based on lm
LM1_Cau <- lmList(value ~ date | Coral_ID, data= Cau1_melt)
Cau1_wet$Wetweight <- predict(LM1_Cau, Cau1_wet)

LM2_Cau <- lmList(value ~ date | Coral_ID, data= Cau2_melt)
Cau2_wet$Wetweight <- predict(LM2_Cau, Cau2_wet)

LM3_Cau <- lmList(value ~ date | Coral_ID, data= Cau3_melt)
Cau3_wet$Wetweight <- predict(LM3_Cau, Cau3_wet)

# R2 can not be calculated, as we only have two data points per fragment
Cau_wet_comp <- rbind(Cau1_wet, Cau2_wet, Cau3_wet)

# write csv file with predicted wet weight without R2, as there are only two data points per fragment
write.csv(Cau_wet_comp, file = "Data/Cau_predicted_wetweight.csv")





####################################### SOFT CORALS #############################################
remove(list = ls())

Soft <- read.csv("Data/Soft.csv")
str(Soft)

# substract pömpel weight from soft coral wet weight
Soft$'20210423'<-Soft$wet_weight_1 - Soft$wet_weight_p
Soft$'20210517'<-Soft$wet_weight_2 - Soft$wet_weight_p
Soft$'20210610'<-Soft$wet_weight_3 - Soft$wet_weight_p

#######Tabelle mit relevanten Informationen (Soft corals)
Soft_new<-Soft[,c(1,10,11,12)]

#####separat to species
Soft_new$species <- Soft_new$Coral_ID %>%  substr(1,3)

Xen <- Soft_new %>% filter(species == "Xen") %>% 
  subset(select = -c(species))

Sin<-Soft_new %>% filter(species == "Sin") %>% 
  subset(select = -c(species))

######melt function
Xen <- as.data.frame(Xen)
Xen_melt <-reshape::melt(Xen)
Xen_melt <- dplyr::rename(Xen_melt, date = variable)

Sin <-as.data.frame(Sin)
Sin_melt <-reshape::melt(Sin)
Sin_melt <- dplyr::rename(Sin_melt, date = variable)

####### Date as Date
Xen_melt$date <- ymd(Xen_melt$date)

Sin_melt$date <- ymd(Sin_melt$date)

rm(Sin, Soft, Xen, Soft_new)


######## XENIA ################

ggplot(data=Xen_melt, aes(x=date, y=value, color=Coral_ID)) +
  geom_point() +
  labs(x = "Date", y = "Wetweight (g)") + 
  geom_smooth(method = "lm", se = FALSE, size = 0.5)

###### get Experiment dates and calculate wet weight per day
Data <- read.csv(file = "Data/Raw_Photosynthesis_Respiration_final_20210630.csv", fileEncoding="UTF-8-BOM", header = TRUE)
Data_sub <- Data %>% select(date, fragment_ID, Species)

# get only rows where Xenia is included (single and mix) and use only the dates 
Data_Xen <- subset(Data_sub, grepl("Xen", Data_sub$fragment_ID))
Data_Xen_date <- unique(Data_Xen$date)

# Create list of Xen ID and cross all Xen with a date
Coral_ID <- as.factor(c("XenA1", "XenA2", "XenA3", "XenB1", "XenB2","XenB3", "XenC1", "XenC2", "XenC3"))
Xen_wet <- cross_df(list(date = Data_Xen_date, Coral_ID = Coral_ID))
Xen_wet$date <- ymd(Xen_wet$date)

rm(Data, Data_sub, Data_Xen, Data_Xen_date)

# Get linear model per Coral_ID & predict wet weight based on lm
LM_Xen <- lmList(value ~ date | Coral_ID, data= Xen_melt)
Xen_wet$Wetweight <- predict(LM_Xen, Xen_wet)

# get R2
Coral_ID <- data.frame(Coral_ID)
Coral_ID$rsquare_wet <- summary(LM_Xen)$r.squared
Xen_wet_comp <- full_join(Xen_wet, Coral_ID, by = "Coral_ID")

# Xen A3 & B2 very low R2 (<0.8)
Coral_ID

# write csv file with predicted wet weight and R
write.csv(Xen_wet_comp, file = "Data/Xenia_predicted_wetweight.csv")

rm(Xen_wet, Coral_ID)



######## SINULARIA ###############

ggplot(data=Sin_melt, aes(x=date, y=value, color=Coral_ID)) +
  geom_point() +
  labs(x = "Date", y = "Wetweight (g)") +
  geom_smooth(method = "lm", se = FALSE, size = 0.5)

###### get Experiment dates and calculate wet weight per day
Data <- read.csv(file = "Data/Raw_Photosynthesis_Respiration_final_20210630.csv", fileEncoding="UTF-8-BOM")
Data_sub <- Data %>% select(date, fragment_ID, Species)

# get only rows where Sin is included (single and mix) and use only the dates 
Data_Sin <- subset(Data_sub, grepl("Sin", Data_sub$fragment_ID))
Data_Sin_date <- unique(Data_Sin$date)

# Create list of Sin ID and cross all Sin with a date
Coral_ID <- as.factor(c("SinA1", "SinA2", "SinA3", "SinB1", "SinB2","SinB3", "SinC1", "SinC2", "SinC3"))
Sin_wet <- cross_df(list(date = Data_Sin_date, Coral_ID = Coral_ID))
Sin_wet$date <- ymd(Sin_wet$date)

rm(Data, Data_sub, Data_Sin, Data_Sin_date)

# Get linear model per Coral_ID & predict wet weight based on lm
LM_Sin <- lmList(value ~ date | Coral_ID, data= Sin_melt)
Sin_wet$Wetweight <- predict(LM_Sin, Sin_wet)

# get R2
Coral_ID <- data.frame(Coral_ID)
Coral_ID$rsquare_wet <- summary(LM_Sin)$r.squared
Sin_wet_comp <- full_join(Sin_wet, Coral_ID, by = "Coral_ID")

# Sin B1, B3 & C1 very low R2 (<0.8) (B3 only 0,191)
Coral_ID

# write csv file with predicted wet weight and R2
write.csv(Sin_wet_comp, file = "Data/Sin_predicted_wetweight.csv")




######################################### STONY CORALS #####################################################
remove(list = ls())

Stony <- read_csv("Data/Stony.csv")
str(Stony)

# substract hook weight from buoyant weight
Stony$'20210412'<-Stony$buyont_weight_1 - Stony$buyont_weight_hook
Stony$'20210517'<-Stony$buyont_weight_2 - Stony$buyont_weight_hook
Stony$'20210621'<-Stony$buyont_weight_3 - Stony$buyont_weight_hook

#######create table with only relevant information
Stony_new<-Stony[c(1,22,23,24)]

#######separat by species
Mdi<-Stony_new[c(1,2,3,4,5,6,7,8,9),]

Pru<-Stony_new[c(10,11,12,13,14,15,16,17,18),]

######melt function
Mdi <- as.data.frame(Mdi)
Mdi_melt<-reshape::melt(Mdi)
Mdi_melt <- dplyr::rename(Mdi_melt, date = variable)

Pru<-as.data.frame(Pru)
Pru_melt<-reshape::melt(Pru)
Pru_melt <- dplyr::rename(Pru_melt, date = variable)

rm(Stony, Mdi, Pru)

####### date as date
Mdi_melt$date<-ymd(Mdi_melt$date)

Pru_melt$date<-ymd(Pru_melt$date)

###########Plot Mdi
ggplot(data=Mdi_melt, aes(x=date, y=value, color=Coral_ID)) +
  geom_point() +
  labs(x = "Date", y = "Buyont weight (g)") + 
  geom_smooth(method = "lm", se = FALSE, size = 0.5)



########## Mdi #########
###### get Experiment dates and calculate wet weight per day (only works on Karas Laptop with csv2)
Data <- read.csv(file = "Data/Raw_Photosynthesis_Respiration_final_20210630.csv", fileEncoding="UTF-8-BOM", header = TRUE)
Data_sub <- Data %>% select(date, fragment_ID, Species)

# get only rows where Mdi is included (single and mix) and use only the dates 
Data_Mdi <- subset(Data_sub, grepl("Mdi", Data_sub$fragment_ID))
Data_Mdi_date <- unique(Data_Mdi$date)

# Create list of Mdi ID and cross all Mdi with a date
Coral_ID <- as.factor(c("MdiA1", "MdiA2", "MdiA3", "MdiB1", "MdiB2","MdiB3", "MdiC1", "MdiC2", "MdiC3"))
Mdi_BW <- cross_df(list(date = Data_Mdi_date, Coral_ID = Coral_ID))
Mdi_BW$date <- ymd(Mdi_BW$date)

rm(Data, Data_sub, Data_Mdi, Data_Mdi_date)

# Get linear model per Coral_ID & predict wet weight based on lm
LM_Mdi <- lmList(value ~ date | Coral_ID, data= Mdi_melt)
Mdi_BW$BW <- predict(LM_Mdi, Mdi_BW)

# get R2
Coral_ID <- data.frame(Coral_ID)
Coral_ID$rsquare_BW <- summary(LM_Mdi)$r.squared
Mdi_BW_comp <- full_join(Mdi_BW, Coral_ID, by = "Coral_ID")

#######MdiB2 (R2= 0.55)
#######all other fragments over 0.9
Coral_ID

# write csv file with predicted wet weight and R2
write.csv(Mdi_BW_comp, file = "Data/Mdi_predicted_BW.csv")

rm(Mdi_BW, Coral_ID)

####### Pru ######

########Plot Pru
ggplot(data=Pru_melt, aes(x=date, y=value, color=Coral_ID)) +
  geom_point() +
  labs(x = "Date", y = "Buyont weight (g)") + 
  geom_smooth(method = "lm", se = FALSE, size = 0.5)

###### get Experiment dates and calculate wet weight per day (only works on my Laptop with csv2)
Data <- read.csv(file = "Data/Raw_Photosynthesis_Respiration_final_20210630.csv", fileEncoding="UTF-8-BOM", header = TRUE)
Data_sub <- Data %>% select(date, fragment_ID, Species)

# get only rows where Pru is included (single and mix) and use only the dates 
Data_Pru <- subset(Data_sub, grepl("Pru", Data_sub$fragment_ID))
Data_Pru_date <- unique(Data_Pru$date)

# Create list of Pru ID and cross all Pru with a date
Coral_ID <- as.factor(c("PruA1", "PruA2", "PruA3", "PruB1", "PruB2","PruB3", "PruC1", "PruC2", "PruC3"))
Pru_BW <- cross_df(list(date = Data_Pru_date, Coral_ID = Coral_ID))
Pru_BW$date <- ymd(Pru_BW$date)

rm(Data, Data_sub, Data_Pru, Data_Pru_date)

# Get linear model per Coral_ID & predict wet weight based on lm
LM_Pru <- lmList(value ~ date | Coral_ID, data= Pru_melt)
Pru_BW$BW <- predict(LM_Pru, Pru_BW)

# get R2
Coral_ID <- data.frame(Coral_ID)
Coral_ID$rsquare_BW <- summary(LM_Pru)$r.squared
Pru_BW_comp <- full_join(Pru_BW, Coral_ID, by = "Coral_ID")

########all above 0.9 -> looking good
Coral_ID

# write csv file with predicted wet weight and R2
write.csv(Pru_BW_comp, file = "Data/Pru_predicted_BW.csv")

rm(Pru_BW, Coral_ID)



