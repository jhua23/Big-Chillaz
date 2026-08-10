#Load Libraries
library(ggplot2)
library(vegan)
library(ggforce)
library(coxphf)
library(survival)
library(survminer)
library(ggh4x)
library(ggeffects)
library(survminer)

#Load TTD Data
ttd.flux <- read.csv('~/Dropbox/Documents/Projects/SaltFlush/TempVar_TTD_15Apr26.csv')
ttd.pulse <- read.csv('~/Dropbox/Documents/Projects/SaltFlush/TempPulse_TTD_2May26.csv')

#Base TTD (hrs) vs Temp Sd Plots
ggplot() +
  geom_jitter(data = ttd.flux, aes(x = Temp_Sd, y = TTD_Hr)) +
  theme_classic() + ylab('Time to Death (hrs)') + xlab('Temperature Variability \n(Standard Deviation)') +
  facet_wrap(~TTD_Temp_Trt)
  
ggplot() +
  geom_jitter(data = ttd.flux, aes(x = Temp_Sd, y = TTD_Hr)) +
  theme_classic() + ylab('Time to Death (hrs)') + xlab('Temperature Variability \n(Standard Deviation)') +
  facet_wrap(~TTD_Temp_Trt)


ggplot() +
  geom_jitter(data = ttd.pulse[ttd.pulse$Exposure %in% c('Early', 'Late'),], 
              aes(x = Temp_Sd, y = TTD_Hr)) +
  facet_grid(TTD_Temp_Trt~Exposure) +
  ylab('Time to Death (hrs)') + xlab('Temperature Variability \n(Standard Deviation)') +
  theme_classic()

#Clean data for models
ttd.pulse <- ttd.pulse[!(ttd.pulse$TTD_Hr %in% c(NA)),] #Remove any row that we do not have a time to death hour data point for
ttd.pulse <- ttd.pulse[!(ttd.pulse$Status %in% c(NA)),] #Remove any row that we do not have a final status data point for

ttd.pulse[!(ttd.pulse$TTD_Trt %in% c('NaCl')),'Temp_Trt'] <- 'Control' #Create a universal control instead of individual temp control groups?

ttd.pulse$Temp_Trt <- factor(ttd.pulse$Temp_Trt, levels = c('Control', '5', '8', '12', '18', '24')) #Reorder average temperature factor levels

ttd.flux <- ttd.flux[!(ttd.flux$TTD_Hr %in% c(NA)),] #Remove any row that we do not have a time to death hour data point for
ttd.flux <- ttd.flux[!(ttd.flux$Status %in% c(NA)),] #Remove any row that we do not have a final status data point for

ttd.flux[!(ttd.flux$TTD_Trt %in% c('NaCl')),'Temp_Trt'] <- 'Control' #Create a universal control instead of individual temp control groups?
ttd.flux$Temp_Trt <- factor(ttd.flux$Temp_Trt, levels = c('Control', 'A', 'B', 'C', 'D', 'E', 'F')) #Reorder average temperature factor levels


###########################################
##### Cox Proportional Hazards Models #####
###########################################

#NOTE: These models are all broken up to test Jess's results (where the data was more combined) -- we had similar findings
#NOTE: Moving forward we should combine some of these models -- the only problem would be if 2025 TTDs were included in this analysis 


#Pulse Early 20C TTD
pulse.mod.20.early <- coxphf(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt),
                    maxstep = .1,
                    maxit = 1000,
                    data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(20) & ttd.pulse$Exposure %in% c('', 'Early') ,])

#Pulse Early 11C TTD
pulse.mod.11.early <- coxphf(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt),
                       maxstep = .1,
                       maxit = 1000,
                       data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(11) & ttd.pulse$Exposure %in% c('', 'Early') ,])

#Pulse Late 20C TTD
pulse.mod.20.late <- coxphf(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt),
                             maxstep = .1,
                             maxit = 1000,
                             data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(20) & ttd.pulse$Exposure %in% c('', 'Late') ,])

#Pulse Late 11C TTD
pulse.mod.11.late <- coxphf(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt),
                             maxstep = 0.001,
                             maxit = 100000,
                             data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(11) & ttd.pulse$Exposure %in% c('', 'Late') ,])

#Pulse Model Summaries 
summary(pulse.mod.20.early)
summary(pulse.mod.11.early)
summary(pulse.mod.20.late)
summary(pulse.mod.11.late)


#Flux 20C TTD
flux.mod.20 <- coxphf(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt),
                             maxstep = .1,
                             maxit = 1000,
                             data = ttd.flux[ttd.flux$TTD_Temp_Trt %in% c(20),])

#Flux 11C TTD
flux.mod.11 <- coxphf(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt),
                      maxstep = .1,
                      maxit = 1000,
                      data = ttd.flux[ttd.flux$TTD_Temp_Trt %in% c(11),])

#Flux Summaries
summary(flux.mod.20)
summary(flux.mod.11)

#Quick Creation of datasheets to plot
#Include the room temperatures (constant 21.5) -- recalculate the temps from the loggers
#Flux
model.output.flux <- data.frame('HR' = c(exp(flux.mod.20$coefficients), exp(flux.mod.11$coefficients)), 
                           'Temp_Mean' = rep(c(12.4, 11.8, 11.8, 11.7, 11.0, 12.2), times = 2),
                           'Temp_Sd' = rep(c(0.11, 1.55, 3.82, 4.21, 7.07, 7.41), times = 2),
                           'TTD_Temp' = rep(rep(c(20, 11), each = 6)))

#Pulse
model.output.pulse <- data.frame('HR' = c(exp(pulse.mod.20.early$coefficients), exp(pulse.mod.11.early$coefficients), 
                                          exp(pulse.mod.20.late$coefficients), exp(pulse.mod.11.late$coefficients)),
                                 'Temp_Mean' = rep(c(14.68, 15.29, 16.47, 14.91, 16.68), times = 4),
                                 'Temp_Sd' = rep(c(6.70, 6.18, 4.66, 2.510, 4.680), times = 4),
                                 'Exposure' = rep(c('Early', 'Late'), each = 10),
                                 'TTD_Temp' = rep(rep(c(20, 11), each = 5), times = 2))

#Rough Hazard Plots to compare to Jess's plots

#Pulse Hazard Ratio vs Average Temperature
ggplot() +
  geom_point(data = model.output.pulse, aes(x = Temp_Mean, y = HR)) +
  ggh4x::facet_grid2(Exposure~TTD_Temp, scales="free_y", independent = "y") + 
  theme_classic()

#Pulse Hazard Ratio vs Temperature Sd
ggplot() +
  geom_point(data = model.output.pulse, aes(x = Temp_Sd, y = HR)) +
  ggh4x::facet_grid2(Exposure~TTD_Temp, scales="free_y", independent = "y") + 
  theme_classic()

#Flux Hazard Ratio vs Average Temperature
ggplot() +
  geom_point(data = model.output.flux, aes(x = Temp_Mean, y = HR)) +
  facet_grid2(~TTD_Temp, scales="free_y") + 
  theme_classic()

#Flux Hazard Ratio vs Average Sd
ggplot() +
  geom_point(data = model.output.flux, aes(x = Temp_Sd, y = HR)) +
  facet_grid2(~TTD_Temp, scales="free_y") + 
  theme_classic()



#Time to Death Survival Curves

#Pulse Early 20C
pulse.20.early.plot <- ggsurvplot(survfit(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt), 
                                       data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(20) & ttd.pulse$Exposure %in% c('', 'Early'),]), 
                               data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(20) & ttd.pulse$Exposure %in% c('', 'Early'),], 
                               risk.table = FALSE,  censor = FALSE,
                               palette = c('black', '#2D6CDF', '#2FA7A0', '#8CBF88', '#E6A23C', '#D95C4A'),
                               legend.labs = c('Control', '5C', '8C', '12C', '18C', '24C'))$plot 
pulse.20.early.plot + theme_classic() + xlab('Hours')

#Pulse Early 11C
pulse.11.early.plot <- ggsurvplot(survfit(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt), 
                                          data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(11) & ttd.pulse$Exposure %in% c('', 'Early'),]), 
                                  data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(11) & ttd.pulse$Exposure %in% c('', 'Early'),], 
                                  risk.table = FALSE,  censor = FALSE,
                                  palette = c('black', '#2D6CDF', '#2FA7A0', '#8CBF88', '#E6A23C', '#D95C4A'),
                                  legend.labs = c('Control', '5C', '8C', '12C', '18C', '24C'))$plot 
pulse.11.early.plot + theme_classic() + xlab('Hours')

#Pulse Late 20C
pulse.20.late.plot <- ggsurvplot(survfit(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt), 
                                          data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(20) & ttd.pulse$Exposure %in% c('', 'Late'),]), 
                                  data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(20) & ttd.pulse$Exposure %in% c('', 'Late'),], 
                                  risk.table = FALSE,  censor = FALSE,
                                  palette = c('black', '#2D6CDF', '#2FA7A0', '#8CBF88', '#E6A23C', '#D95C4A'),
                                  legend.labs = c('Control', '5C', '8C', '12C', '18C', '24C'))$plot 
pulse.20.late.plot + theme_classic() + xlab('Hours')

#Pulse Late 11C
pulse.11.late.plot <- ggsurvplot(survfit(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt), 
                                          data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(11) & ttd.pulse$Exposure %in% c('', 'Late'),]), 
                                  data = ttd.pulse[ttd.pulse$TTD_Temp_Trt %in% c(11) & ttd.pulse$Exposure %in% c('', 'Late'),], 
                                  risk.table = FALSE,  censor = FALSE,
                                  palette = c('black', '#2D6CDF', '#2FA7A0', '#8CBF88', '#E6A23C', '#D95C4A'),
                                  legend.labs = c('Control', '5C', '8C', '12C', '18C', '24C'))$plot 
pulse.11.late.plot + theme_classic() + xlab('Hours')

#Flux 20C
flux.20.plot <- ggsurvplot(survfit(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt), 
                                        data = ttd.flux[ttd.flux$TTD_Temp_Trt %in% c(20),]), 
                                 data = ttd.flux[ttd.flux$TTD_Temp_Trt %in% c(20),], 
                                 risk.table = FALSE,  censor = FALSE,
                                 palette = c('black', '#2D6CDF', '#2FA7A0', '#8CBF88', '#C9C56B', '#E6A23C', '#D95C4A'),
                                 legend.labs = c('Control', 'A', 'B', 'C', 'D', 'E', 'F'))$plot 
flux.20.plot + theme_classic() + xlab('Hours')

#Flux 11C
flux.11.plot <- ggsurvplot(survfit(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt), 
                                   data = ttd.flux[ttd.flux$TTD_Temp_Trt %in% c(11),]), 
                           data = ttd.flux[ttd.flux$TTD_Temp_Trt %in% c(11),], 
                           risk.table = FALSE,  censor = FALSE,
                           palette = c('black', '#2D6CDF', '#2FA7A0', '#8CBF88', '#C9C56B', '#E6A23C', '#D95C4A'),
                           legend.labs = c('Control', 'A', 'B', 'C', 'D', 'E', 'F'))$plot 
flux.11.plot + theme_classic() + xlab('Hours')

