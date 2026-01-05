
library(tidyverse)
library(ggpubr)

remove(list = ls())

########read in table dor linear regression
Lin_Reg <- read_csv("Data/Lin_Reg.csv")

# Pru had a bad R2 thus some extra fragments were later on used to get a better lin reg
Pru_extra <- read_csv("Data/Pru_dw_afdw_2.csv")
Pru_extra$DW <- Pru_extra$DW1 + Pru_extra$DW2 # Two tiegel were used, as the water volume was too much for one
Pru_extra$AW <- Pru_extra$AW1 + Pru_extra$AW2

#######check if all columns are numeric
# test
str(Lin_Reg)

####delete unnessecary columns
Lin_Reg_new<-Lin_Reg[,c(1,2,3,6,7,8,10,11,15,16)]
Pru_extra_new <- Pru_extra[,c(1,2,3,16,17,19,20)]

######calculate AFDW (dry weight minus Ash weight)
Lin_Reg_new$AFDW <- Lin_Reg_new$DWT - Lin_Reg_new$AWT
Pru_extra_new$AFDW <- Pru_extra_new$DW - Pru_extra_new$AW

######calculate buoyant weight without hooks
Lin_Reg_new$BW <- Lin_Reg_new$Buyontweight - Lin_Reg_new$Buyontweighthook
Pru_extra_new$BW <- Pru_extra_new$Buyontweight - Pru_extra_new$Buyontweighthook


#######new tables separated by species
Cau<-Lin_Reg_new%>%subset(Species=="Cau")

Pey<-Lin_Reg_new%>%subset(Species=="Pey")

Xen<-Lin_Reg_new%>%subset(Species=="Xen")

Sin<-Lin_Reg_new%>%subset(Species=="Sin")

Mdi<-Lin_Reg_new%>%subset(Species=="Mdi")

Pru<-Lin_Reg_new%>%subset(Species=="Pru")


###########delete unnessecary information
rm(Lin_Reg, Lin_Reg_new, Pru_extra)

###Macroalgae
Cau_final<-Cau[,c(1,3,6,11)]
Pey_final<-Pey[,c(1,3,6,11)]

#####Soft corals
Xen_final<-Xen[,c(1,3,6,11)]
Sin_final<-Sin[,c(1,3,6,11)]

#######Stony corals
Mdi_final<-Mdi[,c(1,2,3,7,11,12)]
Pru_final<-Pru[,c(1,2,3,7,11,12)]
Pru_final_extra <- Pru_extra_new[,c(1,2,3,8,9)]

#######delete old tables
rm(Cau, Pey,Pru, Mdi, Xen, Sin, Pru_extra_new)



# make overview graph
Mdi_sub <- Mdi_final %>% dplyr::select(Species, AFDW)
Pru_sub <- Pru_final %>% dplyr::select(Species, AFDW)
Pru_sub_extra <- Pru_final_extra %>% dplyr::select(Species, AFDW)
Xen_sub <- Xen_final %>% dplyr::select(Species, AFDW)
Sin_sub <- Sin_final %>% dplyr::select(Species, AFDW)
Cau_sub <- Cau_final %>% dplyr::select(Species, AFDW)
Pey_sub <- Pey_final %>% dplyr::select(Species, AFDW)

all <- rbind(Mdi_sub, Pru_sub, Pru_sub_extra, Xen_sub, Sin_sub, Cau_sub, Pey_sub)

ggplot(all, aes(x=Species, y=AFDW))+
  geom_point()



##########linear models #####
# Get predicted AFDW based on linear regression from wet weight and AFDW
# Formula is predicted AFDW = Intercept + slope * Wetweight.

######### XENIA ##########
M_Xen <- ggplot(Xen_final,aes(x = Wetweight, y = AFDW)) + 
  geom_point() + 
  geom_smooth(method = "lm", se=FALSE, size = 0.5) +
  stat_regline_equation(label.y = 0.12, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0.11, aes(label = ..rr.label..)) +
  labs(y="AFDW (g)", x = "Wetweight (g)", title = "Xenia sp.")
####### no outlier (R2=0.91)

Xenia <- read.csv("Data/Xenia_predicted_wetweight.csv")
# Get linear model per Coral_ID & predict AFDW based on lm
LM_Xen <- lm(AFDW ~ Wetweight, data= Xen_final)
Xenia$AFDW <- predict(LM_Xen, Xenia)

# get R2
Xenia$rsquare_AFDW <- summary(LM_Xen)$r.squared

write.csv(Xenia, file = "Data/Xenia_predicted_AFDW.csv")


######## SINULARIA #########
M_Sin <- ggplot(Sin_final,aes(y = AFDW, x = Wetweight)) + 
  geom_point() + 
  geom_smooth(method = "lm", se=FALSE, size = 0.5) +
  stat_regline_equation(label.y = 0.41, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0.39, aes(label = ..rr.label..)) +
  labs(y="AFDW (g)", x = "Wetweight (g)", title = "Sinularia sp.")
####### no outlier (R2=0.95)

Sinularia <- read.csv("Data/Sin_predicted_wetweight.csv")
# Get linear model per Coral_ID & predict AFDW based on lm
LM_Sin <- lm(AFDW ~ Wetweight, data= Sin_final)
Sinularia$AFDW <- predict(LM_Sin, Sinularia)

# get R2
Sinularia$rsquare_AFDW <- summary(LM_Sin)$r.squared

write.csv(Sinularia, file = "Data/Sin_predicted_AFDW.csv")

rm(LM_Sin, LM_Xen, Xen_final, Sin_final)

####### PEYSSONNELLIA #########
M_Pey <- ggplot(Pey_final,aes(y = AFDW, x = Wetweight)) + 
  geom_point() + 
  geom_smooth(method = "lm", se=FALSE, size = 0.5) +
  stat_regline_equation(label.y = 0.2, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0.19, aes(label = ..rr.label..)) +
  labs(y="AFDW (g)", x = "Wetweight (g)", title = "Peyssonnelia sp.")
####### no outlier (R2=0.94)

Peyssonellia <- read.csv("Data/Pey_predicted_wetweight.csv")

# Get linear model per Coral_ID & predict AFDW based on lm
LM_Pey <- lm(AFDW ~ Wetweight, data= Pey_final)
Peyssonellia$AFDW <- predict(LM_Pey, Peyssonellia)

# get R2
Peyssonellia$rsquare_AFDW <- summary(LM_Pey)$r.squared

write.csv(Peyssonellia, file = "Data/Pey_predicted_AFDW.csv")



######### CAULERPA ######
M_Cau <- ggplot(Cau_final,aes(y = AFDW, x = Wetweight)) + 
  geom_point() + 
  geom_smooth(method = "lm", se=FALSE, size = 0.5) +
  stat_regline_equation(label.y = 0.06, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0.058, aes(label = ..rr.label..)) +
  labs(y="AFDW (g)", x = "Wetweight (g)", title = "Caulerpa sp.")
####### no outlier (R2=0.91)

Caulerpa <- read.csv("Data/Cau_predicted_wetweight.csv")

# Get linear model per Coral_ID & predict AFDW based on lm
LM_Cau <- lm(AFDW ~ Wetweight, data= Cau_final)
Caulerpa$AFDW <- predict(LM_Cau, Caulerpa)

# get R2
Caulerpa$rsquare_AFDW <- summary(LM_Cau)$r.squared

write.csv(Caulerpa, file = "Data/Cau_predicted_AFDW.csv")

rm(Cau_final, LM_Cau, LM_Pey, Pey_final)

########### MDI ################
M_Mdi <- ggplot(Mdi_final,aes(y = AFDW, x = BW )) + 
  geom_point() + 
  geom_smooth(method = "lm", se=FALSE, size = 0.5) +
  stat_regline_equation(label.y = 0.06, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0.058, aes(label = ..rr.label..)) +
  labs(y="AFDW (g)", x = "Buoyant weight (g)", title = "Montipora digitata")
####### no outlier (R2=0.82)
#### no need to split into colonies

MDI <- read.csv("Data/MDI_predicted_BW.csv")

# Get linear model per Coral_ID & predict AFDW based on lm
LM_MDI <- lm(AFDW ~ BW, data= Mdi_final)
MDI$AFDW <- predict(LM_MDI, MDI)

# get R2
MDI$rsquare_AFDW <- summary(LM_MDI)$r.squared

write.csv(MDI, file = "Data/Mdi_predicted_AFDW.csv")

############## PRU ###############

# Pru has a negative AFDW, and four other outliers which need to be deleted (problems with air brushing Pru...)
Pru_final <- Pru_final %>%
  filter(CoralID != "Franzi_PruA2(yellow)") %>% 
  filter(CoralID != "Franzi_PruC1(green)") %>% 
  filter(CoralID != "Pru_lin_B2") %>% 
  filter(CoralID != "Pru1")

Pru_final_extra <- Pru_final_extra %>%
  filter(CoralID != "Pru_B3")

#old
 ggplot(Pru_final,aes(y = AFDW, x = BW )) + 
  geom_point() + 
  geom_smooth(method = "lm", se=FALSE, size = 0.5) +
  stat_regline_equation(label.y = 0.09, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0.087, aes(label = ..rr.label..)) +
  labs(y="AFDW (g)", x = "Buoyant weight (g)", title = "Porites rus")
###### R2: 0.52, not perfect, yet best we got and splitting in colonies does not make it better
#(Reason for lower R2 is probably problem with getting all the tissue via air brushing)

#extra Pru
ggplot(Pru_final_extra,aes(y = AFDW, x = BW )) + 
  geom_point() + 
  geom_smooth(method = "lm", se=FALSE, size = 0.5) +
  stat_regline_equation(label.y = 0.09, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0.087, aes(label = ..rr.label..)) +
  labs(y="AFDW (g)", x = "Buoyant weight (g)", title = "Porites rus")

#combine pru data
Pru_final2 <- Pru_final %>% dplyr::select(-Surfacenew)

Pru_all <- rbind(Pru_final2,Pru_final_extra)

M_Pru <-ggplot(Pru_all,aes(y = AFDW, x = BW )) + 
  geom_point() + 
  geom_smooth(method = "lm", se=FALSE, size = 0.5) +
  stat_regline_equation(label.y = 0.09, aes(label = ..eq.label..)) +
  stat_regline_equation(label.y = 0.087, aes(label = ..rr.label..)) +
  labs(y="AFDW (g)", x = "Buoyant weight (g)", title = "Porites rus")
# R2: 0.8

PRU <- read.csv("Data/Pru_predicted_BW.csv")

# Get linear model per Coral_ID & predict AFDW based on lm
LM_PRU <- lm(AFDW ~ BW, data= Pru_all)
PRU$AFDW <- predict(LM_PRU, PRU)

# get R2
PRU$rsquare_AFDW <- summary(LM_PRU)$r.squared

write.csv(PRU, file = "Data/Pru_predicted_AFDW.csv")


# overview graph
Mdi_AFDW <- MDI %>% dplyr::select(Coral_ID, AFDW) %>% 
            mutate(Spec = "Mdi")
Pru_AFDW <- PRU %>% dplyr::select(Coral_ID, AFDW) %>% 
  mutate(Spec = "Pru")
Cau_AFDW <- Caulerpa %>% dplyr::select(Coral_ID, AFDW) %>% 
  mutate(Spec = "Cau")
Pey_AFDW <- Peyssonellia %>% dplyr::select(Coral_ID, AFDW) %>% 
  mutate(Spec = "Pey")
Xen_AFDW <- Xenia %>% dplyr::select(Coral_ID, AFDW) %>% 
  mutate(Spec = "Xen")
Sin_AFDW <- Sinularia %>% dplyr::select(Coral_ID, AFDW) %>% 
  mutate(Spec = "Sin")

all_AFDW <- rbind(Mdi_AFDW, Pru_AFDW, Pey_AFDW, Cau_AFDW, Xen_AFDW, Sin_AFDW)

ggplot(all_AFDW, aes(x= Spec, y=AFDW))+
  geom_point()


# For M&M Wet weight correlation to AFDW
# Make one graph
arranged_M <- ggarrange(
  M_Xen, M_Sin, M_Cau, M_Pey,M_Mdi, M_Pru,
  labels = c("a)", "b)", "c)", "d)", "e)", "f)"),
  label.x = 0,
  label.y = 0.95,
  common.legend = TRUE,
  legend = "bottom",
  ncol = 2, nrow =3,
  hjust = -0.5,
  vjust = 0)

ggsave("Graphs/Wetweight_to_AFDW.png", width=12, height= 15, limitsize=FALSE, dpi= 700, arranged_M)




########## From here on we tested if colonies per species made a difference in AFDW, yet we found none
########## Thus NOT necessary to split up in colonies anymore
########Mdi separated by Colony, gives no better R2 therefore we use whole dataset to get AFDW per MDI
######## A
# MdiColA<-Mdi_final%>%subset(Colony=="A")
# 
# ggplot(MdiColA, aes(x = AFDW, y = BW)) +
#   geom_point() +
#   geom_smooth(method = "lm", se = FALSE, size = 0.5) +
#   labs(x = "AFDW (g)", y = "Buyont weight (g)")
# 
# Mdi <- read.csv("Data/Mdi_predicted_BW.csv")
# MdiA <- Mdi[c(1:105),]
# 
# # Get linear model per Coral_ID & predict AFDW based on lm
# LM_MdiA <- lm(AFDW ~ BW, data=MdiColA)
# MdiA$AFDW <- predict(LM_MdiA, MdiA)
# 
# # get R2
# MdiA$rsquare_AFDW <- summary(LM_MdiA)$r.squared
# 
# 
# rm(LM_MdiA, Mdi, MdiColA)
# 
# ######## B
# MdiColB<-Mdi_final%>%subset(Colony=="B")
# 
# ggplot(MdiColB, aes(x = AFDW, y = BW)) +
#   geom_point() +
#   geom_smooth(method = "lm", se = FALSE, size = 0.5) +
#   labs(x = "AFDW (g)", y = "Buyont weight (g)")
# 
# Mdi <- read.csv("Data/Mdi_predicted_BW.csv")
# MdiB <- Mdi[c(106:210),]
# 
# # Get linear model per Coral_ID & predict AFDW based on lm
# LM_MdiB <- lm(AFDW ~ BW, data=MdiColB)
# MdiB$AFDW <- predict(LM_MdiB, MdiB)
# 
# # get R2
# MdiB$rsquare_AFDW <- summary(LM_MdiB)$r.squared
# 
# rm(LM_MdiB, Mdi, MdiColB)
# 
# 
# ####### C
# #######very bad regression; no growth
# MdiColC<-Mdi_final%>%subset(Colony=="C")
# 
# ggplot(MdiColC, aes(x = AFDW, y = BW)) +
#   geom_point() +
#   geom_smooth(method = "lm", se = FALSE, size = 0.5) +
#   labs(x = "AFDW (g)", y = "Buyont weight (g)")
# 
# Mdi <- read.csv("Data/Mdi_predicted_BW.csv")
# MdiC <- Mdi[c(211:315),]
# 
# # Get linear model per Coral_ID & predict AFDW based on lm
# LM_MdiC <- lm(AFDW ~ BW, data=MdiColC)
# MdiC$AFDW <- predict(LM_MdiC, MdiC)
# 
# # get R2
# MdiC$rsquare_AFDW <- summary(LM_MdiC)$r.squared
# 
# 
# rm(LM_MdiC, Mdi, MdiColC)
# 
# Mdi_percol <-rbind(MdiA, MdiB, MdiC)
# 
# rm(MdiA, MdiB, MdiC, Mdi_final, Mdi)
# 
# 
# 
# ######### PRU #############
# 
# PruColA<-Pru_final%>%subset(Colony=="A")
# 
# ggplot(PruColA, aes(x = AFDW, y = BW)) +
#   geom_point() +
#   geom_smooth(method = "lm", se = FALSE, size = 0.5) +
#   labs(x = "AFDW (g)", y = "Buyont weight (g)")
# 
# Pru <- read.csv("Data/Pru_predicted_BW.csv")
# PruA <- Pru[c(1:105),]
# 
# # Get linear model per Coral_ID & predict AFDW based on lm
# LM_PruA <- lm(AFDW ~ BW, data=PruColA)
# PruA$AFDW <- predict(LM_PruA, PruA)
# 
# # get R2
# PruA$rsquare_AFDW <- summary(LM_PruA)$r.squared
# 
# 
# rm(LM_PruA, Pru, PruColA)
# 
# ######## B
# PruColB<-Pru_final%>%subset(Colony=="B")
# 
# ####### Daten fehlen!!!!
# ggplot(PruColB, aes(x = AFDW, y = BW)) +
#   geom_point() +
#   geom_smooth(method = "lm", se = FALSE, size = 0.5) +
#   labs(x = "AFDW (g)", y = "Buyont weight (g)")
# 
# Pru <- read.csv("Data/Pru_predicted_BW.csv")
# PruB <- Pru[c(106:210),]
# 
# # Get linear model per Coral_ID & predict AFDW based on lm
# LM_PruB <- lm(AFDW ~ BW, data=PruColB)
# PruB$AFDW <- predict(LM_PruB, PruB)
# 
# # get R2
# PruB$rsquare_AFDW <- summary(LM_PruB)$r.squared
# 
# rm(LM_PruB, Pru, PruColB)
# 
# 
# ####### C
# PruColC<-Pru_final%>%subset(Colony=="C")
# 
# ggplot(PruColC, aes(x = AFDW, y = BW)) +
#   geom_point() +
#   geom_smooth(method = "lm", se = FALSE, size = 0.5) +
#   labs(x = "AFDW (g)", y = "Buyont weight (g)")
# 
# Pru <- read.csv("Data/Pru_predicted_BW.csv")
# PruC <- Pru[c(211:315),]
# 
# # Get linear model per Coral_ID & predict AFDW based on lm
# LM_PruC <- lm(AFDW ~ BW, data=PruColC)
# PruC$AFDW <- predict(LM_PruC, PruC)
# 
# # get R2
# PruC$rsquare_AFDW <- summary(LM_PruC)$r.squared
# 
# 
# rm(LM_PruC, Pru, PruColC)
# 
# Pru_percol<-rbind(PruA, PruB, PruC)



