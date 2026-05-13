setwd(dirname(rstudioapi::getActiveDocumentContext()$path))


library('rEDM')
library('dplyr')
library('tidyverse')
library('glmmTMB')
library(ggeffects)   # For ggpredict
library(ggplot2) 
########################################################### global map
CV_community_s_ph <-read.csv("acidification.deoxygenation.stbility.csv")


CV_community_s_ph2<-CV_community_s_ph[CV_community_s_ph$species=="foodweb",] 


# Part : Food web staility
summary(model_full<-glmmTMB(CV_community_ln ~ scale(deoxgen_rate) + scale(PH_rate) +
                              scale(oxgen_mean_ln) +
                              scale(PH_mean_ln) +
                              (1 | type),
                            data=CV_community_s_ph2,
                            family = gaussian()))





######### PH_rate
preds <- ggpredict(model_full, terms = "PH_rate")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
# 
fig3_acidification_f<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="solid") +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       #x=expression(atop("Tr(J)",paste(bold(symbol('\254'))," higher structural stability"))),
       x=expression(paste(bold(symbol('\254'))," Acidification [pH units/year]")),
       y=expression(atop("Ln(stability of foodweb)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  #scale_colour_manual(name="S-I-time", labels = c("low(25% quantile)", "medium(50% quantile)","high(75% quantile)"), values=c("#E7B800","#009E73","#FC4E07"))+
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  scale_x_continuous(limit = c(-0.35,0.25))

fig3_acidification_f



#If the plot becomes cluttered, make points semi-transparent
fig3_acidification_f<-fig3_acidification_f +geom_point(data = CV_community_s_ph2,aes(x = PH_rate, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1) +
  geom_smooth(data = CV_community_s_ph2,aes(x = PH_rate, y = CV_community_ln, color = type),method = "lm", se = FALSE, size = 1, linetype="solid") +
  scale_color_manual(values = c("#00BA38","#F8766D", "#619CFF"))+labs(color = "") 

fig3_acidification_f





fig3_acidification_f <- fig3_acidification_f +
  geom_point(
    data = CV_community_s_ph2,
    aes(x = PH_rate, y = CV_community_ln, color = type),
    shape = 19, size = 1.5, alpha = 1) +
  geom_smooth(
    data = CV_community_s_ph2,
    aes(x = PH_rate, y = CV_community_ln, color = type, linetype = type),
    method = "lm", se = FALSE, size = 1) +
  scale_color_manual(values = c("#00BA38", "#F8766D", "#619CFF")) +
  scale_linetype_manual(values = c("solid", "solid", "dashed")) +
  labs(color = "", linetype = "")

fig3_acidification_f




######### deoxgenation
preds <- ggpredict(model_full, terms = "deoxgen_rate")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
fig3_deoxgenation_f<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="solid") +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x=expression(paste(bold(symbol('\254'))," Deoxygenation [mg per litre/year]")),
       y=expression(atop("Ln(stability of foodweb)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  #scale_x_continuous(limit = c(-0.07,0.07))
  scale_x_continuous(limit = c(-0.10,0.09))

fig3_deoxgenation_f



#If the plot becomes cluttered, make points semi-transparent
fig3_deoxgenation_f<-fig3_deoxgenation_f +geom_point(data = CV_community_s_ph2,aes(x = deoxgen_rate, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1) +
  geom_smooth(data = CV_community_s_ph2,aes(x = deoxgen_rate, y = CV_community_ln, color = type),method = "lm", se = FALSE, size = 1, linetype="solid") +
  scale_color_manual(values = c("#00BA38","#F8766D","#619CFF"))+labs(color = "") 
fig3_deoxgenation_f





######### mean PH
preds <- ggpredict(model_full, terms = "PH_mean_ln")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
fig3_PH_mean_ln_f<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="dashed") +
  #geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x="Ln(mean pH)",
       y=expression(atop("Ln(stability of foodweb)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  scale_x_continuous(limit = c(1,3))

fig3_PH_mean_ln_f


#If the plot becomes cluttered, make points semi-transparent
fig3_PH_mean_ln_f<-fig3_PH_mean_ln_f +geom_point(data = CV_community_s_ph2,aes(x = PH_mean_ln, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1)  
fig3_PH_mean_ln_f



######### mean oxygen
preds <- ggpredict(model_full, terms = "oxgen_mean_ln")  
preds <-as.data.frame(preds)
fig3_oxgen_mean_ln_f<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="dashed") +
  #geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x="Ln(mean oxygen[mg per litre])",
       y=expression(atop("Ln(stability of foodweb)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  scale_x_continuous(limit = c(1,3))

fig3_oxgen_mean_ln_f


#If the plot becomes cluttered, make points semi-transparent
fig3_oxgen_mean_ln_f<-fig3_oxgen_mean_ln_f +geom_point(data = CV_community_s_ph2,aes(x = oxgen_mean_ln, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1)  
fig3_oxgen_mean_ln_f





####################################################
######### Part 2: Producers
####################################################
CV_community_s_ph3<-CV_community_s_ph[CV_community_s_ph$species=="phytoplankton",]
cor(CV_community_s_ph3$CV_community_ln,CV_community_s_ph2$CV_community_ln )
cor(CV_community_s_ph3$PH_rate,CV_community_s_ph2$PH_rate )
# Part : producers
summary(model_full<-glmmTMB(CV_community_ln ~ scale(deoxgen_rate) + scale(PH_rate) +
                              scale(oxgen_mean_ln) +
                              scale(PH_mean_ln) +
                              (1 | type),
                            data=CV_community_s_ph3,
                            family = gaussian()))





######### PH_rate
preds <- ggpredict(model_full, terms = "PH_rate")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
# 
fig3_acidification_p<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="solid") +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       #x=expression(atop("Tr(J)",paste(bold(symbol('\254'))," higher structural stability"))),
       x=expression(paste(bold(symbol('\254'))," Acidification [pH units/year]")),
       y=expression(atop("Ln(stability of producer)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,2.5))+
  scale_x_continuous(limit = c(-0.35,0.25))

fig3_acidification_p



#If the plot becomes cluttered, make points semi-transparent
fig3_acidification_p<-fig3_acidification_p +geom_point(data = CV_community_s_ph3,aes(x = PH_rate, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1) +
  geom_smooth(data = CV_community_s_ph3,aes(x = PH_rate, y = CV_community_ln, color = type),method = "lm", se = FALSE, size = 1, linetype="solid") +
  scale_color_manual(values = c("#00BA38","#F8766D", "#619CFF"))+labs(color = "")

fig3_acidification_p







######### deoxgenation
preds <- ggpredict(model_full, terms = "deoxgen_rate")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
fig3_deoxgenation_p<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="solid") +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x=expression(paste(bold(symbol('\254'))," Deoxygenation [mg per litre/year]")),
       y=expression(atop("Ln(stability of producer)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,2.5))+
  #scale_x_continuous(limit = c(-0.07,0.07))
  scale_x_continuous(limit = c(-0.10,0.09))

fig3_deoxgenation_p



#If the plot becomes cluttered, make points semi-transparent
fig3_deoxgenation_p<-fig3_deoxgenation_p +geom_point(data = CV_community_s_ph3,aes(x = deoxgen_rate, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1) +
  geom_smooth(data = CV_community_s_ph3,aes(x = deoxgen_rate, y = CV_community_ln, color = type),method = "lm", se = FALSE, size = 1, linetype="solid") +
  scale_color_manual(values = c("#00BA38","#F8766D","#619CFF"))+labs(color = "") 
fig3_deoxgenation_p




######### mean PH
preds <- ggpredict(model_full, terms = "PH_mean_ln")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
fig3_PH_mean_ln_p<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="dashed") +
  #geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x="Ln(mean pH)",
       y=expression(atop("Ln(stability of producer)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  scale_x_continuous(limit = c(1,3))

fig3_PH_mean_ln_p


#If the plot becomes cluttered, make points semi-transparent
fig3_PH_mean_ln_p<-fig3_PH_mean_ln_p +geom_point(data = CV_community_s_ph3,aes(x = PH_mean_ln, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1)  
fig3_PH_mean_ln_p



######### mean oxygen
preds <- ggpredict(model_full, terms = "oxgen_mean_ln")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
fig3_oxgen_mean_ln_p<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="dashed") +
  #geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x="Ln(mean oxygen[mg per litre])",
       y=expression(atop("Ln(stability of producer)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  scale_x_continuous(limit = c(1,3))

fig3_oxgen_mean_ln_p




#If the plot becomes cluttered, make points semi-transparent
fig3_oxgen_mean_ln_p<-fig3_oxgen_mean_ln_p +geom_point(data = CV_community_s_ph3,aes(x = oxgen_mean_ln, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1)  
fig3_oxgen_mean_ln_p







####################################################
######### Part 3: consumers
####################################################

CV_community_s_ph2<-CV_community_s_ph[CV_community_s_ph$species=="zooplankton",]
# Part : connsumers
summary(model_full<-glmmTMB(CV_community_ln ~ scale(deoxgen_rate) + scale(PH_rate) +
                              scale(oxgen_mean_ln) +
                              scale(PH_mean_ln) +
                              (1 | type),
                            data=CV_community_s_ph2,
                            family = gaussian()))



######### PH_rate
preds <- ggpredict(model_full, terms = "PH_rate")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
# 
fig3_acidification_c<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="solid") +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       #x=expression(atop("Tr(J)",paste(bold(symbol('\254'))," higher structural stability"))),
       x=expression(paste(bold(symbol('\254'))," Acidification [pH units/year]")),
       y=expression(atop("Ln(stability of consumer)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  #scale_colour_manual(name="S-I-time", labels = c("low(25% quantile)", "medium(50% quantile)","high(75% quantile)"), values=c("#E7B800","#009E73","#FC4E07"))+
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  scale_x_continuous(limit = c(-0.35,0.25))

fig3_acidification_c



#If the plot becomes cluttered, make points semi-transparent
fig3_acidification_c<-fig3_acidification_c +geom_point(data = CV_community_s_ph2,aes(x = PH_rate, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1) +
  geom_smooth(data = CV_community_s_ph2,aes(x = PH_rate, y = CV_community_ln, color = type),method = "lm", se = FALSE, size = 1, linetype="solid") +
  scale_color_manual(values = c("#00BA38","#F8766D", "#619CFF"))+labs(color = "") 

fig3_acidification_c







######### deoxgenation
preds <- ggpredict(model_full, terms = "deoxgen_rate")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
fig3_deoxgenation_c<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="solid") +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x=expression(paste(bold(symbol('\254'))," Deoxygenation [mg per litre/year]")),
       y=expression(atop("Ln(stability of consumer)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  #scale_x_continuous(limit = c(-0.07,0.07))
  scale_x_continuous(limit = c(-0.10,0.09))

fig3_deoxgenation_c



#If the plot becomes cluttered, make points semi-transparent
fig3_deoxgenation_c<-fig3_deoxgenation_c +geom_point(data = CV_community_s_ph2,aes(x = deoxgen_rate, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1) +
  geom_smooth(data = CV_community_s_ph2,aes(x = deoxgen_rate, y = CV_community_ln, color = type),method = "lm", se = FALSE, size = 1, linetype="solid") +
  scale_color_manual(values = c("#00BA38","#F8766D","#619CFF"))+labs(color = "") 
fig3_deoxgenation_c





######### mean PH
preds <- ggpredict(model_full, terms = "PH_mean_ln")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
fig3_PH_mean_ln_c<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="dashed") +
  #geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x="Ln(mean pH)",
       y=expression(atop("Ln(stability of consumer)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  scale_x_continuous(limit = c(1,3))

fig3_PH_mean_ln_c




#If the plot becomes cluttered, make points semi-transparent
fig3_PH_mean_ln_c<-fig3_PH_mean_ln_c +geom_point(data = CV_community_s_ph2,aes(x = PH_mean_ln, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1)  
fig3_PH_mean_ln_c



######### mean oxygen
preds <- ggpredict(model_full, terms = "oxgen_mean_ln")  # or terms = "x1 [all]" for all unique values
preds <-as.data.frame(preds)
fig3_oxgen_mean_ln_c<-ggplot(preds, aes(x = x, y = predicted)) +
  geom_line(aes(x = x, y = predicted),size=1.5, linetype="dashed") +
  #geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill = "gray15",linetype = "dashed", size=NA) +
  labs(title = "",
       x="Ln(mean oxygen[mg per litre])",
       y=expression(atop("Ln(stability of consumer)",paste(" higher stability",bold(symbol('\256'))))),
       color = "") +
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, size = 10), legend.position = 'bottom') +
  theme(plot.title = element_text(hjust = 0.5,size=12), legend.position='bottom')+
  guides(color = guide_legend(nrow = 1))+
  theme(axis.title.y = element_text(colour="black",size=11), 
        axis.text.x = element_text(colour="black",size=10),  
        axis.text.y = element_text(colour="black",size=10), 
        axis.title.x = element_text(colour="black",size=11),
        legend.text=element_text(size=9),
        legend.title =element_text(size=9))  +
  scale_y_continuous(limit = c(-1,3))+
  scale_x_continuous(limit = c(1,3))

fig3_oxgen_mean_ln_c



#If the plot becomes cluttered, make points semi-transparent
fig3_oxgen_mean_ln_c<-fig3_oxgen_mean_ln_c +geom_point(data = CV_community_s_ph2,aes(x = oxgen_mean_ln, y = CV_community_ln, color = type),shape = 19, size = 1.5, alpha = 1)  
fig3_oxgen_mean_ln_c




##################################
library(cowplot)
X11(width=18, height=18)

prow <-plot_grid(
  
  fig3_deoxgenation_f + theme(legend.position="none"),
  fig3_acidification_f + theme(legend.position="none"),
  fig3_PH_mean_ln_f+ theme(legend.position="none"),
  fig3_oxgen_mean_ln_f + theme(legend.position="none"),
  
  fig3_deoxgenation_p + theme(legend.position="none"),
  fig3_acidification_p + theme(legend.position="none"),
  fig3_PH_mean_ln_p+ theme(legend.position="none"),
  fig3_oxgen_mean_ln_p + theme(legend.position="none"),
  
  fig3_deoxgenation_c + theme(legend.position="none"),
  fig3_acidification_c + theme(legend.position="none"),
  fig3_PH_mean_ln_c+ theme(legend.position="none"),
  fig3_oxgen_mean_ln_c + theme(legend.position="none"),
  
  align = 'vh',
  labels = c("a","b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l"),
  label_size = 12,
  hjust = -0,
  ncol  = 4,
  nrow  = 3)

plot_grid(prow) #0.1 is lengend 0.1 height


ggsave(filename = "Fig 2.png", width = 277, height = 212, dpi = 600, units = "mm", device='png')



