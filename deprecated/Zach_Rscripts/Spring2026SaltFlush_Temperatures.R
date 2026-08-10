#Load Libraries
library(ggplot2)
library(lubridate)
library(tidyverse)

#Cleaning Function
fixhobo <- function(Data){
  Data$Date.Time <- mdy_hm(Data$Date.Time)
  #Data$Time <- hms::as_hms(Data$Date.Time)
  Data$Date <- as.Date(Data$Date.Time)
  Data$Day <- day(Data$Date.Time)
  return(Data)
}

#Temperature Flux Temp Logger Data
PoolA <- read.csv('Data/RawLoggerData/Experiment1/PoolA.csv')
PoolB <- read.csv('Data/RawLoggerData/Experiment1/PoolB.csv')
PoolC <- read.csv('Data/RawLoggerData/Experiment1/PoolC.csv')
PoolD <- read.csv('Data/RawLoggerData/Experiment1/PoolD.csv')
PoolE <- read.csv('Data/RawLoggerData/Experiment1/PoolE.csv')
PoolF <- read.csv('Data/RawLoggerData/Experiment1/PoolF.csv')

PoolA <- fixhobo(PoolA)
PoolB <- fixhobo(PoolB)
PoolC <- fixhobo(PoolC)
PoolD <- fixhobo(PoolD)
PoolE <- fixhobo(PoolE)
PoolF <- fixhobo(PoolF)

PoolA$trt <- 'A' 
PoolB$trt <- 'B' 
PoolC$trt <- 'C' 
PoolD$trt <- 'D' 
PoolE$trt <- 'E' 
PoolF$trt <- 'F' 

colnames(PoolA)[3] <- 'Temp'
colnames(PoolB)[3] <- 'Temp'
colnames(PoolC)[3] <- 'Temp'
colnames(PoolD)[3] <- 'Temp'
colnames(PoolE)[3] <- 'Temp'
colnames(PoolF)[3] <- 'Temp'

#Sunday at 1 12-Apr
flux.temps <- rbind(PoolA[,c(3,9:12)], PoolB[,c(3,9:12)], PoolC[,c(3,9:12)], 
                    PoolD[,c(3,9:12)], PoolE[,c(3,9:12)],PoolF[,c(3,9:12)])


ggplot() + 
  geom_line(data = flux.temps, aes(x = Date.Time, y = Temp, col = as.factor(trt))) +
  theme_classic()

flux.temps <- flux.temps[which(flux.temps$Date.Time > as.POSIXct('2026-03-31 12:30:00', tz = 'UTC')),]
flux.temps <- flux.temps[which(flux.temps$Date.Time < as.POSIXct('2026-04-08 12:30:00', tz = 'UTC')),]

time_seq <- seq(from = as.POSIXct('2026-04-08 12:30:00', tz = 'UTC'), by = "5 mins", length.out = 1152)

added.data <- data.frame('Date.Time' = time_seq,
                         'Temp' = rep(21.5, times = 1152),
                         #'Time' =  hms::as_hms(time_seq),
                         'Date' = as.Date(time_seq),
                         'Day' = day(time_seq))

added.data <- rbind(added.data, added.data, added.data, added.data, added.data, added.data)
added.data$trt <- rep(c('A', 'B', 'C', 'D', 'E', 'F'), each = 1152)

flux.temps <- rbind(flux.temps, added.data)
flux.temps$pulse_time <- NA
flux.temps$study <- 'OG'

ggplot() +
  geom_line(data = flux.temps, aes(x = Date.Time, y = Temp, col = as.factor(trt))) +
  theme_classic()

avg.temps <- flux.temps %>%
  group_by(trt) %>%
  summarise(mean.temp = mean(Temp),
            sd.temp = sd(Temp),
            N = n())


#Temperature Pulse Temp Logger Data
A5 <- read.csv('Data/RawLoggerData/Remix5C_A_24Apr26.csv')
A8 <- read.csv('Data/RawLoggerData/Remix8C_A_24Apr26.csv')
A12 <- read.csv('Data/RawLoggerData/Remix12C_A_24Apr26.csv')
A18 <- read.csv('Data/RawLoggerData/Remix18C_A_24Apr26.csv')
A24 <- read.csv('Data/RawLoggerData/Remix24C_A_24Apr26.csv')

B5 <- read.csv('Data/RawLoggerData/Remix5C_B_24Apr26.csv')
B8 <- read.csv('Data/RawLoggerData/Remix8C_B_24Apr26.csv')
B12 <- read.csv('Data/RawLoggerData/Remix12C_B_24Apr26.csv')
B18 <- read.csv('Data/RawLoggerData/Remix18C_B_24Apr26.csv')
B24 <- read.csv('Data/RawLoggerData/Remix24C_B_24Apr26.csv')

X12 <- read.csv('Data/RawLoggerData/Constant11C_X12_24Apr26.csv')


A5 <- fixhobo(A5)
A8 <- fixhobo(A8)
A12 <- fixhobo(A12)
A18 <- fixhobo(A18)
A24 <- fixhobo(A24)

B5 <- fixhobo(B5)
B8 <- fixhobo(B8)
B12 <- fixhobo(B12)
B18 <- fixhobo(B18)
B24 <- fixhobo(B24)

X12 <- fixhobo(X12)

A5$trt <- 'A5'
A8$trt <- 'A8'
A12$trt <- 'A12'
A18$trt <- 'A18'
A24$trt <- 'A24'

B5$trt <- 'B5'
B8$trt <- 'B8'
B12$trt <- 'B12'
B18$trt <- 'B18'
B24$trt <- 'B24'

X12$trt <- 'X12'

colnames(A5)[3] <- 'Temp'
colnames(A8)[3] <- 'Temp'
colnames(A12)[3] <- 'Temp'
colnames(A18)[3] <- 'Temp'
colnames(A24)[3] <- 'Temp'

colnames(B5)[3] <- 'Temp'
colnames(B8)[3] <- 'Temp'
colnames(B12)[3] <- 'Temp'
colnames(B18)[3] <- 'Temp'
colnames(B24)[3] <- 'Temp'

colnames(X12)[3] <- 'Temp'

pulse.temps <- rbind(A5[,c(3,9:12)], A8[,c(3,9:12)], A12[,c(3,9:12)], A18[,c(3,9:12)], A24[,c(3,9:12)],
      B5[,c(3,9:12)], B8[,c(3,9:12)], B12[,c(3,9:12)], B18[,c(3,9:12)], B24[,c(3,9:12)],X12[,c(3,9:12)])


pulse.temps <- pulse.temps[which(pulse.temps$Date.Time > as.POSIXct('2026-04-16 13:09:00')),]
pulse.temps <- pulse.temps[which(pulse.temps$Date.Time < as.POSIXct('2026-04-23 13:09:00')),]

time_seq <- seq(from = as.POSIXct('2026-04-23 13:09:00'), by = "5 mins", length.out = 1728)

added.data <- data.frame('Date.Time' = time_seq,
                         'Temp' = rep(21.5, times = 1728),
                         #'Time' =  hms::as_hms(time_seq),
                         'Date' = as.Date(time_seq),
                         'Day' = day(time_seq))

added.data <- rbind(added.data, added.data, added.data, added.data, added.data, added.data, added.data)
added.data$trt <- rep(c('A5', 'A8', 'A12', 'B5', 'B8', 'B12', "X12"), each = 1728)

#Add in 3 days  to 18 and 24
time_seq.24 <- seq(from = as.POSIXct('2026-04-23 13:09:00'), by = "5 mins", length.out = 864)

added.data.24 <- data.frame('Date.Time' = time_seq.24,
                         'Temp' = rep(21.5, times = 864),
                         #'Time' =  hms::as_hms(time_seq.24),
                         'Date' = as.Date(time_seq.24),
                         'Day' = day(time_seq.24))

added.data.24 <- rbind(added.data.24, added.data.24, added.data.24, added.data.24)
added.data.24$trt <- rep(c('A24', 'A18', 'B24', 'B18'), each = 864)

pulse.temps <- rbind(pulse.temps, added.data, added.data.24)

pulse.temps$pulse_time <- 'Late'
pulse.temps[grep('A', pulse.temps$trt),'pulse_time'] <- 'Early'
pulse.temps$study <- 'remix'

ggplot() +
  geom_line(data = pulse.temps, aes(x = Date.Time, y = Temp, col = trt)) +
  theme_classic()

avg.temps <- pulse.temps %>%
  group_by(trt) %>%
  summarise(mean.temp = mean(Temp),
            sd = sd(Temp),
            N = n())


#Spring 2025 Temperature Temp Logger Data
hv25 <- read.csv('Data/RawLoggerData/ChorusFrogHighVarabilityTemp_Pool_13Apr25.csv')
lv25 <- read.csv('Data/RawLoggerData/ChorusFrogLowVarabilityTemp_Pool_13Apr25.csv')

hv25 <- fixhobo(hv25)
lv25 <- fixhobo(lv25)

hv25$trt <- 'High' 
lv25$trt <- 'Low'

colnames(hv25)[3] <- 'Temp'
colnames(lv25)[3] <- 'Temp'

#Sunday at 1 12-Apr
temps25 <- rbind(hv25[,c(3,9:12)], lv25[,c(3,9:12)])

temps25 <- temps25[which(temps25$Date.Time > as.POSIXct('2025-04-04 11:18:00', tz = 'UTC')),]
temps25 <- temps25[which(temps25$Date.Time < as.POSIXct('2025-04-11 15:00:00', tz = 'UTC')),]

time_seq.hv <- seq(from = as.POSIXct('2025-04-11 15:00:00'), by = "5 mins", length.out = 864)

added.data.hv <- data.frame('Date.Time' = time_seq.hv,
                         'Temp' = rep(21.5, times = 864),
                         #'Time' =  hms::as_hms(time_seq.hv),
                         'Date' = as.Date(time_seq.hv),
                         'Day' = day(time_seq.hv))

added.data.hv$trt <- rep(c('High'), each = 864)


time_seq.lv <- seq(from = as.POSIXct('2025-04-11 15:03:00'), by = "5 mins", length.out = 1728)

added.data.lv <- data.frame('Date.Time' = time_seq.lv,
                            'Temp' = rep(21.5, times = 1728),
                            #'Time' =  hms::as_hms(time_seq.lv),
                            'Date' = as.Date(time_seq.lv),
                            'Day' = day(time_seq.lv))

added.data.lv$trt <- rep(c('Low'), each = 1728)

temps25 <- rbind(temps25, added.data.hv, added.data.lv)

temps25$pulse_time <- NA
temps25$study <- 'microcosm'

ggplot() +
  geom_line(data = temps25, aes(x = Date.Time, y = Temp, col = trt)) +
  theme_classic()

avg.temps <- temps25 %>%
  group_by(trt) %>%
  summarise(mean.temp = mean(Temp),
            sd = sd(Temp),
            N = n())



temp.logger.data <- rbind(flux.temps, pulse.temps, temps25)
temp.logger.data <- temp.logger.data[,-c(4)]

ggplot() +
  geom_line(data = temp.logger.data[temp.logger.data$study %in% c('microcosm'),], aes(x = Date.Time, y = Temp)) +
  facet_wrap(~trt) + theme_classic()
  
  
#write.csv(temp.logger.data, 'Data/ChillazOG_Remix_Microcosm_Temperature_logger.csv', row.names = FALSE)

test <- read.csv('Data/ChillazOG_Remix_Microcosm_Temperature_logger.csv')

#########################################################
################ TTD Loggers ############################
#########################################################

flux_11C <- read.csv('Data/RawLoggerData/OG11C_TTD_16Apr26.csv')
flux_20C <- read.csv('Data/RawLoggerData/OG20C_TTD_16Apr26.csv')

#Pulse or Remix TTD loggers include air temperature measurements at the beginning
pulse_11C <- read.csv('Data/RawLoggerData/RemixTTD_11C_4May26.csv')
pulse_20C <- read.csv('Data/RawLoggerData/RemixTTD_20C_4May26.csv')



#Cleaning Function
fixhobo <- function(Data){
  Data$Date.Time <- mdy_hm(Data$Date.Time)
  #Data$Time <- hms::as_hms(Data$Date.Time)
  Data$Date <- as.Date(Data$Date.Time)
  Data$Day <- day(Data$Date.Time)
  return(Data)
}

colnames(flux_11C)[c(2,3)] <- c('Date.Time', 'Temp')
colnames(flux_20C)[c(2,3)] <- c('Date.Time', 'Temp')
colnames(pulse_11C)[c(2,3)] <- c('Date.Time', 'Temp')
colnames(pulse_20C)[c(2,3)] <- c('Date.Time', 'Temp')

flux_11C <- fixhobo(flux_11C)
flux_20C <- fixhobo(flux_20C)

pulse_11C$Date.Time <- ymd_hms(pulse_11C$Date.Time)
pulse_11C$Date <- as.Date(pulse_11C$Date.Time)
pulse_11C$Day <- day(pulse_11C$Date.Time)

pulse_20C$Date.Time <- ymd_hms(pulse_20C$Date.Time)
pulse_20C$Date <- as.Date(pulse_20C$Date.Time)
pulse_20C$Day <- day(pulse_20C$Date.Time)

#ggplot() +
 # geom_line(data = flux_11C, aes(x = Date.Time, y = Temp)) +
  #theme_classic()

#Trim logger data to TTD duration
flux_11C <- flux_11C[which(flux_11C$Date.Time > as.POSIXct('2026-04-12 17:00:00', tz = 'UTC')),]
flux_11C <- flux_11C[which(flux_11C$Date.Time < as.POSIXct('2026-04-15 17:00:00', tz = 'UTC')),]

flux_20C <- flux_20C[which(flux_20C$Date.Time > as.POSIXct('2026-04-12 17:00:00', tz = 'UTC')),]
flux_20C <- flux_20C[which(flux_20C$Date.Time < as.POSIXct('2026-04-15 17:00:00', tz = 'UTC')),]

pulse_11C_24_18 <- pulse_11C[which(pulse_11C$Date.Time > as.POSIXct('2026-04-25 13:00:00', tz = 'UTC')),]
pulse_11C_24_18 <- pulse_11C_24_18[which(pulse_11C_24_18$Date.Time < as.POSIXct('2026-04-28 13:00:00', tz = 'UTC')),]

pulse_20C_24_18 <- pulse_20C[which(pulse_20C$Date.Time > as.POSIXct('2026-04-25 13:00:00', tz = 'UTC')),]
pulse_20C_24_18 <- pulse_20C_24_18[which(pulse_20C_24_18$Date.Time < as.POSIXct('2026-04-28 13:00:00', tz = 'UTC')),]

pulse_11C_12_8_5 <- pulse_11C[which(pulse_11C$Date.Time > as.POSIXct('2026-04-29 13:00:00', tz = 'UTC')),]
pulse_11C_12_8_5 <- pulse_11C_12_8_5[which(pulse_11C_12_8_5$Date.Time < as.POSIXct('2026-05-02 13:00:00', tz = 'UTC')),]

pulse_20C_12_8_5 <- pulse_20C[which(pulse_20C$Date.Time > as.POSIXct('2026-04-29 13:00:00', tz = 'UTC')),]
pulse_20C_12_8_5 <- pulse_20C_12_8_5[which(pulse_20C_12_8_5$Date.Time < as.POSIXct('2026-05-02 13:00:00', tz = 'UTC')),]


ggplot() +
 #geom_line(data = flux_20C, aes(x = Date.Time, y = Temp)) +
 #geom_line(data = flux_11C, aes(x = Date.Time, y = Temp)) +
 #geom_line(data = pulse_11C_24_18, aes(x = Date.Time, y = Temp)) +
 #geom_line(data = pulse_20C_24_18, aes(x = Date.Time, y = Temp)) +
 #geom_line(data = pulse_11C_12_8_5, aes(x = Date.Time, y = Temp)) +
 geom_line(data = pulse_20C_12_8_5, aes(x = Date.Time, y = Temp)) +
 theme_classic()

#Check time periods -- TTD ran for ~72 hours
#difftime(max(pulse_20C_12_8_5$Date.Time), min(pulse_20C_12_8_5$Date.Time), units = "hours")

flux_11C$study <- 'OG'
flux_11C$trt_temp <- 11
flux_11C$trt <- 'A_B_C_D_E_F'

flux_20C$study <- 'OG'
flux_20C$trt_temp <- 20
flux_20C$trt <- 'A_B_C_D_E_F'

pulse_11C_24_18$study <- 'Remix'
pulse_11C_24_18$trt_temp <- 11
pulse_11C_24_18$trt <- '24A_24B_18A_18B'

pulse_20C_24_18$study <- 'Remix'
pulse_20C_24_18$trt_temp <- 20
pulse_20C_24_18$trt <- '24A_24B_18A_18B'

pulse_11C_12_8_5$study <- 'Remix'
pulse_11C_12_8_5$trt_temp <- 11
pulse_11C_12_8_5$trt <- '12A_12B_8A_8B_5A_5B'

pulse_20C_12_8_5$study <- 'Remix'
pulse_20C_12_8_5$trt_temp <- 20
pulse_20C_12_8_5$trt <- '12A_12B_8A_8B_5A_5B'

ttd.temp.logger.data <- rbind(flux_11C[,c(2,3,9,11:13)], flux_20C[,c(2,3,9,11:13)], pulse_11C_24_18[,c(2,3,9,11:13)],
                              pulse_20C_24_18[,c(2,3,9,11:13)], pulse_11C_12_8_5[,c(2,3,9,11:13)],
                              pulse_20C_12_8_5[,c(2,3,9,11:13)])

ggplot() +
  geom_line(data = ttd.temp.logger.data, aes(x = Date.Time, y = Temp, group = trt)) +
  ggh4x::facet_grid2(study~trt_temp, scales = "free", independent = "x") + theme_classic()

#write.csv(ttd.temp.logger.data, 'Data/ChillazOG_Remix_TTD_Temperature_logger.csv', row.names = FALSE)
#ttd.temp.logger.data <- read.csv('Data/ChillazOG_Remix_TTD_Temperature_logger.csv')
