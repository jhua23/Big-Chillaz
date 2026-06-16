#Load Libraries
library(ggplot2)
library(lubridate)
library(tidyverse)

#Cleaning Function
fixhobo <- function(Data){
  Data$Date.Time <- mdy_hm(Data$Date.Time)
  Data$Time <- hms::as_hms(Data$Date.Time)
  Data$Date <- as.Date(Data$Date.Time)
  Data$Day <- day(Data$Date.Time)
  return(Data)
}

#Temperature Flux Temp Logger Data
PoolA <- read.csv('Data/RawLoggerData/PoolA_0SD.csv')
PoolB <- read.csv('Data/RawLoggerData/PoolB_2SD.csv')
PoolC <- read.csv('Data/RawLoggerData/PoolC_4SD.csv')
PoolD <- read.csv('Data/RawLoggerData/PoolD_6SD.csv')
PoolE <- read.csv('Data/RawLoggerData/PoolE_8SD.csv')
PoolF <- read.csv('Data/RawLoggerData/PoolF_10SD.csv')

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
flux.temps <- rbind(PoolA[,c(3,9:13)], PoolB[,c(3,9:13)], PoolC[,c(3,9:13)], 
                    PoolD[,c(3,9:13)], PoolE[,c(3,9:13)],PoolF[,c(3,9:13)])


ggplot() + 
  geom_line(data = flux.temps, aes(x = Date.Time, y = Temp, col = as.factor(trt))) +
  theme_classic()

flux.temps <- flux.temps[which(flux.temps$Date.Time > as.POSIXct('2026-03-31 12:30:00', tz = 'UTC')),]
flux.temps <- flux.temps[which(flux.temps$Date.Time < as.POSIXct('2026-04-08 12:30:00', tz = 'UTC')),]

time_seq <- seq(from = as.POSIXct('2026-04-08 12:30:00', tz = 'UTC'), by = "5 mins", length.out = 1152)

added.data <- data.frame('Date.Time' = time_seq,
                         'Temp' = rep(21.5, times = 1152),
                         'Time' =  hms::as_hms(time_seq),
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
A5 <- read.csv('Data/RawLoggerData/Pulse4C_A_24Apr26.csv')
A8 <- read.csv('Data/RawLoggerData/Pulse8C_A_24Apr26.csv')
A12 <- read.csv('Data/RawLoggerData/Pulse12C_A_24Apr26.csv')
A18 <- read.csv('Data/RawLoggerData/Pulse18C_A_24Apr26.csv')
A24 <- read.csv('Data/RawLoggerData/Pulse24C_A_24Apr26.csv')

B5 <- read.csv('Data/RawLoggerData/Pulse4C_B_24Apr26.csv')
B8 <- read.csv('Data/RawLoggerData/Pulse8C_B_24Apr26.csv')
B12 <- read.csv('Data/RawLoggerData/Pulse12C_B_24Apr26.csv')
B18 <- read.csv('Data/RawLoggerData/Pulse18C_B_24Apr26.csv')
B24 <- read.csv('Data/RawLoggerData/Pulse24C_B_24Apr26.csv')

C <- read.csv('Data/RawLoggerData/Constant11C_C_24Apr26.csv')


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

C <- fixhobo(C)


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

C$trt <- 'X12'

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

colnames(C)[3] <- 'Temp'

pulse.temps <- rbind(A5[,c(3,9:13)], A8[,c(3,9:13)], A12[,c(3,9:13)], A18[,c(3,9:13)], A24[,c(3,9:13)],
      B5[,c(3,9:13)], B8[,c(3,9:13)], B12[,c(3,9:13)], B18[,c(3,9:13)], B24[,c(3,9:13)],C[,c(3,9:13)])


pulse.temps <- pulse.temps[which(pulse.temps$Date.Time > as.POSIXct('2026-04-16 13:09:00')),]
pulse.temps <- pulse.temps[which(pulse.temps$Date.Time < as.POSIXct('2026-04-23 13:09:00')),]


time_seq <- seq(from = as.POSIXct('2026-04-23 13:09:00'), by = "5 mins", length.out = 1728)

added.data <- data.frame('Date.Time' = time_seq,
                         'Temp' = rep(21.5, times = 1728),
                         'Time' =  hms::as_hms(time_seq),
                         'Date' = as.Date(time_seq),
                         'Day' = day(time_seq))

added.data <- rbind(added.data, added.data, added.data, added.data, added.data, added.data, added.data)
added.data$trt <- rep(c('A5', 'A8', 'A12', 'B5', 'B8', 'B12', "X12"), each = 1728)

#Add in 3 days  to 18 and 24
time_seq.24 <- seq(from = as.POSIXct('2026-04-23 13:09:00'), by = "5 mins", length.out = 864)

added.data.24 <- data.frame('Date.Time' = time_seq.24,
                         'Temp' = rep(21.5, times = 864),
                         'Time' =  hms::as_hms(time_seq.24),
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
hv25 <- read.csv('Data/RawLoggerData/ChorusFrogHighVarabilityTemp_Pool_13Apr24.csv')
lv25 <- read.csv('Data/RawLoggerData/ChorusFrogLowVarabilityTemp_Pool_13Apr24.csv')

hv25 <- fixhobo(hv25)
lv25 <- fixhobo(lv25)

hv25$trt <- 'High' 
lv25$trt <- 'Low'

colnames(hv25)[3] <- 'Temp'
colnames(lv25)[3] <- 'Temp'

#Sunday at 1 12-Apr
temps25 <- rbind(hv25[,c(3,9:13)], lv25[,c(3,9:13)])

temps25 <- temps25[which(temps25$Date.Time > as.POSIXct('2025-04-04 11:18:00', tz = 'UTC')),]
temps25 <- temps25[which(temps25$Date.Time < as.POSIXct('2025-04-11 15:00:00', tz = 'UTC')),]

time_seq.hv <- seq(from = as.POSIXct('2025-04-11 15:00:00'), by = "5 mins", length.out = 864)

added.data.hv <- data.frame('Date.Time' = time_seq.hv,
                         'Temp' = rep(21.5, times = 864),
                         'Time' =  hms::as_hms(time_seq.hv),
                         'Date' = as.Date(time_seq.hv),
                         'Day' = day(time_seq.hv))

added.data.hv$trt <- rep(c('High'), each = 864)


time_seq.lv <- seq(from = as.POSIXct('2025-04-11 15:03:00'), by = "5 mins", length.out = 1728)

added.data.lv <- data.frame('Date.Time' = time_seq.lv,
                            'Temp' = rep(21.5, times = 1728),
                            'Time' =  hms::as_hms(time_seq.lv),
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
temp.logger.data <- temp.logger.data[,-c(5)]

ggplot() +
  geom_line(data = temp.logger.data[temp.logger.data$study %in% c('microcosm'),], aes(x = Date.Time, y = Temp)) +
  facet_wrap(~trt) + theme_classic()
  
  
#write.csv(temp.logger.data, 'Data/ChillazOG_Remix_Microcosm_Temperature_logger.csv', row.names = FALSE)
