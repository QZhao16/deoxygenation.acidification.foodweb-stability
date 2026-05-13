setwd(dirname(rstudioapi::getActiveDocumentContext()$path))


library(rEDM)
library(dplyr)
library(tidyverse)
library(glmmTMB)
library(ggeffects)   
library(ggplot2) 
library(piecewiseSEM)
library(lme4)


CV_community_s_ph <-read.csv("acidification.deoxygenation.stbility.csv")

#### structural equation model
library(piecewiseSEM)
library(lme4)

CV_community_s_ph0_1<-CV_community_s_ph[CV_community_s_ph$species=="phytoplankton",]
CV_phyto<-CV_community_s_ph0_1 %>% select(CV_community, Average_species_stability_weighted, Species_synchrony, 
                                          CV_community_ln, Average_species_stability_weighted_ln, Species_synchrony_ln)
colnames(CV_phyto)<- c("phyto_CV_community", "phyto_Average_species_stability_weighted", "phyto_Species_synchrony", 
                       "phyto_CV_community_ln", "phyto_Average_species_stability_weighted_ln", "phyto_Species_synchrony_ln")



CV_community_s_ph0_2<-CV_community_s_ph[CV_community_s_ph$species=="zooplankton",]
CV_zoo<-CV_community_s_ph0_2 %>% select(CV_community, Average_species_stability_weighted, Species_synchrony, 
                                        CV_community_ln, Average_species_stability_weighted_ln, Species_synchrony_ln)
colnames(CV_zoo)<- c("Zoo_CV_community", "Zoo_Average_species_stability_weighted", "Zoo_Species_synchrony", 
                     "Zoo_CV_community_ln", "Zoo_Average_species_stability_weighted_ln", "Zoo_Species_synchrony_ln")



CV_community_s_ph0_3<-CV_community_s_ph[CV_community_s_ph$species=="foodweb",]
CV_foodweb<-CV_community_s_ph0_3 %>% select(CV_community, Average_species_stability_weighted, Species_synchrony, 
                                            phyto_richness_loss, phyto_simpson_loss, zoo_richness_loss, zoo_simpson_loss, trophic_synchronys,
                                            deoxgen_rate, oxgen_mean,  PH_rate,  PH_mean, PH_mean_ln, oxgen_mean_ln,
                                            CV_community_ln, Average_species_stability_weighted_ln, Species_synchrony_ln,
                                            type)
colnames(CV_foodweb)<- c("foodweb_CV_community", "foodweb_Average_species_stability_weighted", "foodweb_Species_synchrony", 
                         "phyto_richness_loss", "phyto_simpson_loss", "zoo_richness_loss", "zoo_simpson_loss", "trophic_synchronys",
                         "deoxgen_rate", "oxgen_mean",  "PH_rate",  "PH_mean", "PH_mean_ln", "oxgen_mean_ln",
                         "foodweb_CV_community_ln", "foodweb_Average_species_stability_weighted_ln", "foodweb_Species_synchrony_ln",
                         "type")  



CV_finals<-as.data.frame( cbind(CV_phyto,CV_zoo,CV_foodweb) )




##
mod.1 <- psem(
  lmer(phyto_Average_species_stability_weighted_ln ~ PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + phyto_richness_loss+phyto_simpson_loss+(1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  lmer(phyto_Species_synchrony_ln ~ PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + phyto_richness_loss+phyto_simpson_loss+(1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  lmer(phyto_CV_community_ln ~ phyto_Average_species_stability_weighted_ln + phyto_Species_synchrony_ln +(1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  
  lmer(phyto_richness_loss ~ PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + (1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  lmer(phyto_simpson_loss ~ PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + (1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  
  lmer(Zoo_Average_species_stability_weighted_ln ~ PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + zoo_richness_loss+zoo_simpson_loss+(1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  lmer(Zoo_Species_synchrony_ln ~ PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + zoo_richness_loss+zoo_simpson_loss+(1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  lmer(Zoo_CV_community_ln ~ Zoo_Average_species_stability_weighted_ln + Zoo_Species_synchrony_ln +(1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  
  lmer(zoo_richness_loss ~ PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + (1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  lmer(zoo_simpson_loss ~ PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + (1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  
  
  lmer(foodweb_CV_community_ln ~ phyto_CV_community_ln+phyto_Average_species_stability_weighted_ln + phyto_Species_synchrony_ln +
         Zoo_CV_community_ln+Zoo_Average_species_stability_weighted_ln + Zoo_Species_synchrony_ln +trophic_synchronys+ (1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  
  lmer(trophic_synchronys ~PH_rate + deoxgen_rate +oxgen_mean_ln+PH_mean_ln + phyto_richness_loss+phyto_simpson_loss+zoo_richness_loss+zoo_simpson_loss+(1 | type), data = CV_finals, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
  
  
  
  
  phyto_Species_synchrony_ln %~~% zoo_simpson_loss,
  
  phyto_Average_species_stability_weighted_ln %~~% zoo_simpson_loss, 
  
  phyto_Species_synchrony_ln %~~% zoo_simpson_loss,
  phyto_Species_synchrony_ln %~~% phyto_Average_species_stability_weighted_ln,
  
  Zoo_CV_community_ln %~~% phyto_Average_species_stability_weighted_ln,
  Zoo_CV_community_ln %~~% zoo_simpson_loss,
  Zoo_CV_community_ln %~~% trophic_synchronys,  
  Zoo_CV_community_ln %~~% phyto_CV_community_ln,
  Zoo_CV_community_ln %~~% phyto_simpson_loss,
  Zoo_CV_community_ln %~~% PH_rate,
  Zoo_CV_community_ln %~~% deoxgen_rate,
  
  Zoo_Average_species_stability_weighted_ln %~~% Zoo_Species_synchrony_ln,
  Zoo_Average_species_stability_weighted_ln %~~% phyto_Average_species_stability_weighted_ln,
  
  phyto_CV_community_ln %~~% trophic_synchronys,  
  phyto_CV_community_ln %~~% PH_rate,
  phyto_CV_community_ln %~~% deoxgen_rate,
  phyto_CV_community_ln %~~% zoo_simpson_loss,
  phyto_CV_community_ln  %~~% phyto_simpson_loss,
  phyto_CV_community_ln %~~% zoo_simpson_loss,
  
  foodweb_CV_community_ln %~~% PH_rate,
  foodweb_CV_community_ln %~~% deoxgen_rate,
  foodweb_CV_community_ln %~~% PH_mean_ln,
  foodweb_CV_community_ln %~~% zoo_simpson_loss,
  
  Zoo_Average_species_stability_weighted_ln %~~% phyto_richness_loss,
  Zoo_Species_synchrony_ln %~~% phyto_richness_loss
)
#summary(mod.1)
summary(mod.1, standardize = "scale") # standardized coefficient



