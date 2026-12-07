#utilise Leaves_decomposition.R, après Exp_Model_K_decay_rate.R

library(tidyr)
library(zoo)
library(dplyr)
library(ggplot2)
library(ggpubr)
library(rstatix)
library(readxl)
library(tikzDevice)
library(patchwork)
library(tidyverse)
library(ggtext)
library(lubridate)


setwd("C:/Users/User/Documents/BleuAtlantic/Research")


#################################################################################
#Import data
data_temperature <- read.csv("rough_data/Temperatures_final.csv",skip = 1, header=TRUE)
data_water <- read.csv("rough_data/mesures_hebdo_final.csv", skip = 1,header=TRUE)
data_soil <- read.csv("rough_data/Soil_parameters_final.csv", header=TRUE)

#1. Clean Temperature Data
data_temperature <- data_temperature%>% mutate(Study.Site=as.factor(Localisation),
                                               Station=paste0(Station,Parcelle),
                                               Date=as.Date(Date,format = "%d/%m/%Y"),
                                               Temperature.1=as.numeric(gsub(",", ".",Température.1)),
                                               Temperature.2=as.numeric(gsub(",", ".",Température.2)),
                                               Temperature.3=as.numeric(gsub(",", ".",Température.3)),
                                               Temperature.4=as.numeric(gsub(",", ".",Température.4)),
                                               Mean.Temperature = as.numeric(gsub(",", ".",Moyenne)), #rowMeans(select(., Temperature.1, Temperature.2, Temperature.3, Temperature.4), na.rm = TRUE),
                                               Immersion=as.factor(Immergé)) %>%
  dplyr::select(Study.Site,Station,Date,Heure,Temperature.1,Temperature.2,Temperature.3,Temperature.4,Mean.Temperature,Immersion,Observation)

#Mean.Temperature : recalculer la moyenne des 4 ?

#2. Clean Weekly data of Salinity (g/L) and Groundwater level (cm under soil surface)
data_water <- data_water%>% mutate(Study.Site=as.factor(Localisation),
                                   Date=as.Date(Date,format = "%d/%m/%Y"),
                                   Groundwater.Depth.cm=as.numeric(Profondeur.de.nappe..cm.),
                                   Salinity.Piezo.30cm=as.numeric(Salinité.à..30cm.piézo..g.L.),
                                   Salinity.Piezo.Surface=as.numeric(Salinité.en.surface.piézo..g.L.),
                                   Salinity.Surface=as.numeric(Salinité.en.surface.dehors..g.L.),
                                   Salinity.Pore.Water.30cm=as.numeric(Salinité.eau.inter..30cm..g.L.)
                                   )%>%
  dplyr::select(Study.Site,Station,Parcelle,Date,Groundwater.Depth.cm,Salinity.Piezo.30cm,Salinity.Piezo.Surface,Salinity.Surface,Salinity.Pore.Water.30cm)

data_water$Parcelle[data_water$Study.Site == "RS"] <- data_water$Station[data_water$Study.Site == "RS"]
data_water$Station <-data_water$Parcelle
data_water<-data_water%>% dplyr::select(-Parcelle) 

#3. Clean Monthly data of pH, DO and redox 
data_soil$pH.piezo.30cm <- gsub(",", ".", data_soil$pH.piezo.30cm)
data_soil$DO.piezo.30cm <- gsub(",", ".", data_soil$DO.piezo.30cm)
data_soil$redox.piezo.30cm <- gsub(",", ".", data_soil$redox.piezo.30cm)
data_soil$pH.eau.de.surface <- gsub(",", ".", data_soil$pH.eau.de.surface)
data_soil$DO.eau.de.surface <- gsub(",", ".", data_soil$DO.eau.de.surface)
data_soil$redox.eau.de.surface <- gsub(",", ".", data_soil$redox.eau.de.surface)
data_soil$pH.eau.inter <- gsub(",", ".", data_soil$pH.eau.inter)
data_soil$DO.eau.inter <- gsub(",", ".", data_soil$DO.eau.inter)
data_soil$redox.eau.inter <- gsub(",", ".", data_soil$redox.eau.inter)

data_soil <- data_soil%>% mutate(Study.Site=as.factor(Localisation),
                                   Date=as.Date(Date,format = "%d/%m/%Y"),
                                   pH.Piezo=as.numeric(pH.piezo.30cm),
                                   DO.Piezo=as.numeric(DO.piezo.30cm),
                                   redox.Piezo=as.numeric(redox.piezo.30cm),
                                   pH.Surface=as.numeric(pH.eau.de.surface),
                                   DO.Surface=as.numeric(DO.eau.de.surface),
                                   redox.Surface=as.numeric(redox.eau.de.surface),
                                   pH.Inter=as.numeric(pH.eau.inter),
                                   DO.Inter=as.numeric(DO.eau.inter),
                                   redox.Inter=as.numeric(redox.eau.inter)
                                   
)%>%
  dplyr::select(Study.Site,Station,Parcelle,Date,pH.Piezo,DO.Piezo,redox.Piezo,pH.Surface,DO.Surface,redox.Surface,pH.Inter,DO.Inter,redox.Inter)

#corriger les noms des réplicats de station dans data_soil
data_soil$Parcelle[data_soil$Study.Site == "RS"] <- data_soil$Station[data_soil$Study.Site == "RS"]
data_soil$Station <- ifelse (data_soil$Parcelle=="1" | data_soil$Parcelle=="2" | data_soil$Parcelle=="3" | data_soil$Parcelle=="4",paste0(data_soil$Station,data_soil$Parcelle),data_soil$Parcelle)
data_soil<-data_soil%>% dplyr::select(-Parcelle) 
data_soil$Station[data_soil$Station=="B1"]<-"RB1"
data_soil$Station[data_soil$Station=="B2"]<-"RB2"
data_soil$Station[data_soil$Station=="B3"]<-"RB3"
data_soil$Station[data_soil$Station=="B4"]<-"RB4"
data_soil$Station[data_soil$Station=="H1"]<-"RH1"
data_soil$Station[data_soil$Station=="H2"]<-"RH2"
data_soil$Station[data_soil$Station=="H3"]<-"RH3"
data_soil$Station[data_soil$Station=="H4"]<-"RH4"

###############################################################################
#réorganiser les données : chaque variable prend et garde une nouvelle valeur lors de chacune de ses mesures

# Définir les dates de début et de fin
start_date <- as.Date("2025-03-15")
end_date <- as.Date("2025-07-01")
all_dates <- data.frame(Date=seq(start_date, end_date, by = "day"))

############
#1. Salinité
subset_sal <- data_water %>% select (Salinity.Piezo.30cm,Date,Station)
wide_sal <- subset_sal %>% 
  pivot_wider(names_from = Station, values_from = Salinity.Piezo.30cm)

df_envt <- all_dates %>%
  left_join(wide_sal, by="Date")

# Remplir les valeurs manquantes avec la dernière valeur connue pour chaque station
for (Station in names(df_envt)[-1]) {
  df_envt[[Station]] <- na.locf0(df_envt[[Station]], fromLast = FALSE)
}

names(df_envt) <- c("Date","Sal.RS1","Sal.RS2","Sal.RS3","B1.1","B1.2","B1.3","B1.4","B2.1",
                     "B2.2","B2.3","B2.4","B3.1","B3.2","B3.3","B3.4","B4.1","B4.2","B4.3","B4.4")
#moyenner les réplicats
df_envt <- df_envt %>% mutate(Sal.B1 = rowMeans(select(., starts_with("B1.")),na.rm=TRUE),
                              Sal.B2=rowMeans(select(., starts_with("B2.")),na.rm=TRUE),
                              Sal.B3 = rowMeans(select(., starts_with("B3.")),na.rm=TRUE), 
                              Sal.B4 = rowMeans(select(., starts_with("B4.")),na.rm=TRUE)) %>%
  select (Date, Sal.RS1, Sal.RS2, Sal.RS3,Sal.B1, Sal.B2, Sal.B3, Sal.B4)

###########
#2. Profondeur d'eau
subset_prof <- data_water %>% select (Groundwater.Depth.cm,Date,Station)
wide_prof <- subset_prof %>% 
  pivot_wider(names_from = Station, values_from = Groundwater.Depth.cm)

df_envt <- df_envt %>%
  left_join(wide_prof, by="Date")

# Remplir les valeurs manquantes avec la dernière valeur connue pour chaque station
for (Station in names(df_envt)[-8]) {
  df_envt[[Station]] <- na.locf0(df_envt[[Station]], fromLast = FALSE)
}

names(df_envt) <- c("Date","Sal.RS1","Sal.RS2","Sal.RS3","Sal.B1" ,"Sal.B2" ,"Sal.B3", "Sal.B4",
                    "Prof.RS1","Prof.RS2","Prof.RS3", 
                    "B1.1","B1.2","B1.3","B1.4","B2.1","B2.2","B2.3","B2.4","B3.1","B3.2","B3.3","B3.4","B4.1","B4.2","B4.3","B4.4")
#moyenner les réplicats
df_envt <- df_envt %>% mutate(Prof.B1 = rowMeans(select(., starts_with("B1.")),na.rm=TRUE),
                              Prof.B2 = rowMeans(select(., starts_with("B2.")),na.rm=TRUE),
                              Prof.B3 = rowMeans(select(., starts_with("B3.")),na.rm=TRUE), 
                              Prof.B4 = rowMeans(select(., starts_with("B4.")),na.rm=TRUE)) %>%
  select ("Date","Sal.RS1","Sal.RS2","Sal.RS3","Sal.B1" ,"Sal.B2" ,"Sal.B3", "Sal.B4",
          "Prof.RS1","Prof.RS2","Prof.RS3","Prof.B1","Prof.B2","Prof.B3","Prof.B4")

######## 
#3.pH, DO, redox

subset_pH <- data_soil %>% select (pH.Piezo,Date,Station) 
subset_DO <- data_soil %>% select (DO.Piezo,Date,Station) 
subset_redox <- data_soil %>% select (redox.Piezo,Date,Station) 

wide_pH <- subset_pH %>% 
  pivot_wider(names_from = Station, values_from = pH.Piezo)
wide_DO <- subset_DO %>% 
  pivot_wider(names_from = Station, values_from = DO.Piezo)
wide_redox <- subset_redox %>% 
  pivot_wider(names_from = Station, values_from = redox.Piezo)

#pH d'abord
df_envt <- df_envt %>%
  left_join(wide_pH, by="Date")
df_envt <- df_envt %>% mutate(pH.B1 = rowMeans(select(., starts_with("RB")),na.rm=TRUE),
                              pH.B2 = rowMeans(select(., starts_with("RH")),na.rm=TRUE),
                              pH.B3 = rowMeans(select(., starts_with("T")),na.rm=TRUE), 
                              pH.B4 = rowMeans(select(., starts_with("A")),na.rm=TRUE)) 
names(df_envt)[c(32:34)] <- c("pH.RS1","pH.RS2","pH.RS3")
df_envt <- df_envt %>%
  select (-c(16:31))

#DO ensuite
df_envt <- df_envt %>%
  left_join(wide_DO, by="Date")
df_envt <- df_envt %>% mutate(DO.B1 = rowMeans(select(., starts_with("RB")),na.rm=TRUE),
                              DO.B2 = rowMeans(select(., starts_with("RH")),na.rm=TRUE),
                              DO.B3 = rowMeans(select(., starts_with("T")),na.rm=TRUE), 
                              DO.B4 = rowMeans(select(., starts_with("A")),na.rm=TRUE)) 
names(df_envt)[c(39:41)] <- c("DO.RS1","DO.RS2","DO.RS3")
df_envt <- df_envt %>%
  select (-c(23:38))

#enfin, redox
df_envt <- df_envt %>%
  left_join(wide_redox, by="Date")
df_envt <- df_envt %>% mutate(redox.B1 = rowMeans(select(., starts_with("RB")),na.rm=TRUE),
                              redox.B2 = rowMeans(select(., starts_with("RH")),na.rm=TRUE),
                              redox.B3 = rowMeans(select(., starts_with("T")),na.rm=TRUE), 
                              redox.B4 = rowMeans(select(., starts_with("A")),na.rm=TRUE)) 
names(df_envt)[c(46:48)] <- c("redox.RS1","redox.RS2","redox.RS3")
df_envt <- df_envt %>%
  select (-c(30:45))

# Remplir les valeurs manquantes avec la dernière valeur connue pour chaque station
for (Station in names(df_envt)[c(16:36)]) {
  df_envt[[Station]] <- na.locf0(df_envt[[Station]], fromLast = FALSE)
}

df_envt <- df_envt[df_envt$Date >= "2025-03-29",] #première mesure à cette date

#########################################################################
#Influence de la moyenne des paramètres sur le % de perte de masse final à T3

#Data frame T3xenvt : 1 ligne = 1 sac relevé à T3 dans 1 site, 1 espèce, 1 moyenne[sal, prof, pH, DO, redox]
T3xenvt <- subsetT3 %>%
  rowwise %>%
  mutate(
    # Construire le nom de la colonne à utiliser (ex: "Sal.RS1" ou "Sal.B1")
    sal_col = paste0("Sal.", Station_simpl),
    prof_col = paste0("Prof.", Station_simpl),
    pH_col = paste0("pH.", Station_simpl),
    DO_col = paste0("DO.", Station_simpl),
    redox_col = paste0("redox.", Station_simpl),
    # Calculer la moyenne de la colonne correspondante dans df_envt
    Mean.Sal = mean(df_envt[[sal_col]], na.rm = TRUE),
    Mean.Prof = mean(df_envt[[prof_col]], na.rm = TRUE),
    Mean.pH = mean(df_envt[[pH_col]], na.rm = TRUE),
    Mean.DO = mean(df_envt[[DO_col]], na.rm = TRUE),
    Mean.redox = mean(df_envt[[redox_col]], na.rm = TRUE)
  ) %>%
  ungroup() %>%
  select(-c(Station,Time.point,Percent.mass.loss))


###influence par période : Dry)29.03-20.04 (dry season) et Wet)21.04-12.06 
#dry season début avril (3 premières semaines) , rain season 21 avril - mi mai ( à partir de 4è semaine)
start_dry =as.Date("2025-03-29")
end_dry=as.Date("2025-04-20")
start_wet=as.Date("2025-04-21")
end_wet=as.Date("2025-06-12")

T3xenvt <- T3xenvt %>%
  rowwise %>%
  mutate(
    # Calculer la moyenne de la colonne correspondante dans df_envt, par période 
    dry.Mean.Sal = mean(df_envt[df_envt$Date <= end_dry, ][[sal_col]], na.rm = TRUE),
    dry.Mean.Prof = mean(df_envt[df_envt$Date <= end_dry, ][[prof_col]], na.rm = TRUE),
    dry.Mean.pH = mean(df_envt[df_envt$Date <= end_dry, ][[pH_col]], na.rm = TRUE),
    dry.Mean.DO = mean(df_envt[df_envt$Date <= end_dry, ][[DO_col]], na.rm = TRUE),
    dry.Mean.redox = mean(df_envt[df_envt$Date <= end_dry, ][[redox_col]], na.rm = TRUE),
    
    wet.Mean.Sal = mean(df_envt[df_envt$Date >= start_wet, ][[sal_col]], na.rm = TRUE),
    wet.Mean.Prof = mean(df_envt[df_envt$Date >= start_wet, ][[prof_col]], na.rm = TRUE),
    wet.Mean.pH = mean(df_envt[df_envt$Date >= start_wet, ][[pH_col]], na.rm = TRUE),
    wet.Mean.DO = mean(df_envt[df_envt$Date >= start_wet, ][[DO_col]], na.rm = TRUE),
    wet.Mean.redox = mean(df_envt[df_envt$Date >= start_wet, ][[redox_col]], na.rm = TRUE)
  ) %>%
  ungroup() %>%
  select(-c(sal_col,prof_col,pH_col,DO_col,redox_col))

#plots 
windows()
#influence moyenne globale ? aucune différence...
boxplot(Calcul.percent.loss ~ Mean.Sal,data=T3xenvt)
boxplot(Calcul.percent.loss ~ Mean.Prof,data=T3xenvt)
boxplot(Calcul.percent.loss ~ Mean.pH,data=T3xenvt)
boxplot(Calcul.percent.loss ~ Mean.DO,data=T3xenvt)
boxplot(Calcul.percent.loss ~ Mean.redox,data=T3xenvt)

#influence dry season ? Aucune diff
boxplot(Calcul.percent.loss ~ dry.Mean.Sal,data=T3xenvt)
boxplot(Calcul.percent.loss ~ dry.Mean.Prof,data=T3xenvt)
boxplot(Calcul.percent.loss ~ dry.Mean.pH,data=T3xenvt)
boxplot(Calcul.percent.loss ~ dry.Mean.DO,data=T3xenvt)
boxplot(Calcul.percent.loss ~ dry.Mean.redox,data=T3xenvt)

#influence wet season ? Aucune diff
boxplot(Calcul.percent.loss ~ wet.Mean.Sal,data=T3xenvt)
boxplot(Calcul.percent.loss ~ wet.Mean.Prof,data=T3xenvt)
boxplot(Calcul.percent.loss ~ wet.Mean.pH,data=T3xenvt)
boxplot(Calcul.percent.loss ~ wet.Mean.DO,data=T3xenvt)
boxplot(Calcul.percent.loss ~ wet.Mean.redox,data=T3xenvt)

###modèle linéaire
mod_1 <- lm(Calcul.percent.loss ~ Mean.Sal + Mean.Prof + Mean.pH + Mean.DO + Mean.redox , data = T3xenvt)
summary(mod_1) # => rien de signif, r2<0.1
mod_2 <- lm(Calcul.percent.loss ~ dry.Mean.Sal + dry.Mean.Prof + dry.Mean.pH + dry.Mean.DO + dry.Mean.redox , data = T3xenvt)
summary(mod_2) # => rien de signif, r2<0.1
mod_3 <- lm(Calcul.percent.loss ~ wet.Mean.Sal + wet.Mean.Prof + wet.Mean.pH + wet.Mean.DO + wet.Mean.redox , data = T3xenvt)
summary(mod_3)# => rien de signif, r2<0.1
mod_interaction <- lm(Calcul.percent.loss ~ Mean.Sal * Mean.Prof + Mean.pH + Mean.DO + Mean.redox, data = T3xenvt)
summary(mod_interaction) # => rien de signif, r2<0.1

##modèle polynomial
mod_poly <- lm(Calcul.percent.loss ~ poly(Mean.Sal, 2) + Mean.Prof + Mean.pH + Mean.DO + Mean.redox, data = T3xenvt)
summary(mod_poly)



##########Influence sur le z final
#Data frame kxenvt : 1 ligne =1 site, 1 espèce, 1k, 1 moyenne[sal, prof, pH, DO, redox]
kxenvt <- k_values %>%
  rowwise %>%
  mutate(
    # Construire le nom de la colonne à utiliser (ex: "Sal.RS1" ou "Sal.B1")
    sal_col = paste0("Sal.", Station_simpl),
    prof_col = paste0("Prof.", Station_simpl),
    pH_col = paste0("pH.", Station_simpl),
    DO_col = paste0("DO.", Station_simpl),
    redox_col = paste0("redox.", Station_simpl),
    # Calculer la moyenne de la colonne correspondante dans df_envt
    Mean.Sal = mean(df_envt[[sal_col]], na.rm = TRUE),
    Mean.Prof = mean(df_envt[[prof_col]], na.rm = TRUE),
    Mean.pH = mean(df_envt[[pH_col]], na.rm = TRUE),
    Mean.DO = mean(df_envt[[DO_col]], na.rm = TRUE),
    Mean.redox = mean(df_envt[[redox_col]], na.rm = TRUE)
  ) %>%
  mutate(
    # Calculer la moyenne de la colonne correspondante dans df_envt, par période 
    dry.Mean.Sal = mean(df_envt[df_envt$Date <= end_dry, ][[sal_col]], na.rm = TRUE),
    dry.Mean.Prof = mean(df_envt[df_envt$Date <= end_dry, ][[prof_col]], na.rm = TRUE),
    dry.Mean.pH = mean(df_envt[df_envt$Date <= end_dry, ][[pH_col]], na.rm = TRUE),
    dry.Mean.DO = mean(df_envt[df_envt$Date <= end_dry, ][[DO_col]], na.rm = TRUE),
    dry.Mean.redox = mean(df_envt[df_envt$Date <= end_dry, ][[redox_col]], na.rm = TRUE),
    
    wet.Mean.Sal = mean(df_envt[df_envt$Date >= start_wet, ][[sal_col]], na.rm = TRUE),
    wet.Mean.Prof = mean(df_envt[df_envt$Date >= start_wet, ][[prof_col]], na.rm = TRUE),
    wet.Mean.pH = mean(df_envt[df_envt$Date >= start_wet, ][[pH_col]], na.rm = TRUE),
    wet.Mean.DO = mean(df_envt[df_envt$Date >= start_wet, ][[DO_col]], na.rm = TRUE),
    wet.Mean.redox = mean(df_envt[df_envt$Date >= start_wet, ][[redox_col]], na.rm = TRUE)
  ) %>%
  ungroup() %>%
  select(-c(sal_col,prof_col,pH_col,DO_col,redox_col))

#plots 
#influence moyenne globale ? aucune différence...
boxplot(k ~ Mean.Sal,data=kxenvt)
boxplot(k ~ Mean.Prof,data=kxenvt)
boxplot(k ~ Mean.pH,data=kxenvt)
boxplot(k ~ Mean.DO,data=kxenvt)
boxplot(k ~ Mean.redox,data=kxenvt)

#influence dry season ? Aucune diff
boxplot(k ~ dry.Mean.Sal,data=kxenvt)
boxplot(k ~ dry.Mean.Prof,data=kxenvt)
boxplot(k ~ dry.Mean.pH,data=kxenvt)
boxplot(k ~ dry.Mean.DO,data=kxenvt)
boxplot(k ~ dry.Mean.redox,data=kxenvt)

#influence wet season ? Aucune diff
boxplot(k ~ wet.Mean.Sal,data=kxenvt)
boxplot(k ~ wet.Mean.Prof,data=kxenvt)
boxplot(k ~ wet.Mean.pH,data=kxenvt)
boxplot(k ~ wet.Mean.DO,data=kxenvt)
boxplot(k ~ wet.Mean.redox,data=kxenvt)

