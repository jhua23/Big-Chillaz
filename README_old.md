This describes the 7 datasets and # R scripts that make up three experiments (Big Chillaz OG, Big Chillaz Remix, and Lil Chillaz Microcosms). 
1. ChillazOG_Remix_Microcosm_Temperature_logger
2. ChillazOG_Remix_TTD_Temperature_logger
3. BigChillazOG_TTD 
4. BigChillazOG_SaltFlush 
5. BigChillazRemix_TTD
6. LilChillazMicrocosms_Surv_Periphyton_destructive
7. LilChillazMicrocosms_Water quality_Phyto

Experiment 1: Big Chillaz OG (Datasets #1, #2, #3, #4) 

Goal: to understand whether there are acute (72 hrs) and chronic (21 d) legacy effects of embryonic exposure to cold temperature variability on tadpole fitness. 

In this experiment, there are three phases. 

Phase 1: We generated 6 temperature regimes and raised chorus frogs from embryos (Gosner 9) to tadpole stage (Gosner 25) to these regimes. The temperatures regimes were designed to manipulate magnitude of temperature variability while keeping average temperature as similar as possible. 

The average ± SD for each of the treatments (A, B, C, D, E, F) are as follows and were generated using temperature logger data from Dataset #1- “Big Chillaz OGRemix_Temperature logger”.
A= 15.5 ± 4.3℃
B= 15.0 ± 4.7℃
C= 15.0 ± 5.5℃
D= 14.8 ± 5.9℃
E= 14.4 ± 7.5℃
F= 15.1 ± 7.5℃[JH1.1][ZG1.2]

Data set #1– “ChillazOG_Remix.Microcosm_Temperature_logger” information:

Temp - logger's temperature reading in Celsius
Date.Time - logger created Date and time column that gives " YYYY-MM-DD hour:minute:second". Unless opened in excel and then the format is” MM/DD/YY hour:minute:second”.
Date - column that separates out the Date from the Date.Time column.
trt - the column indicates the pool that the logger was in. For the Big Chillaz OG study there are 6 temperature regime treatments named (A, B, C, D, E, F).  For the Big Chillaz Remix study there are 11 temperature regime treatments named (A5, A8, A12, A18, A24, B5, B8, B12, B18, B24, X12). For the Lil Chillaz study, there are two temperature regime treatments named (low and high) representing the temperature variability treatments.
pulse_time - this column separates the early vs late treatments (A vs B, in the trt column) for the Big Chillaz Remix study. For the Big Chillaz OG study and the Lil Chillaz Microcosm experiments this column has NA's, since this is not a relevant column.
study - this column indicates if the logger data is from the OG, Remix, or Microcosm study.

Once chorus frogs reached the tadpole stage (Gosner 25), we split tadpoles from each of the six Phase 1 temperature treatments into: Phase 2- NaCl Time to Death (TTD) assay and Phase 3: Salt flush.  

Phase 2: NaCl TTD assay (Dataset #2– “ChillazOG_Remix_TTD_Temperature_logger” and “BigChillazOG_TTD”). 
Goal: TTD assays is to evaluate relative tolerance of tadpoles reared in the different temperature regime treatments from Phase 1. 

Methods: To do this, we exposed tadpoles (Stage 25) from all Phase 1 temperature regimes to a lethal dose of NaCl (5 g/L). We split tadpoles from each of the 10 Phase 1 temperature treatments into two Phase 2- NaCl Time to Death (TTD) assays: TTD assay pool set at 11℃ and TTD assay pool set at 20℃

Response variables: Acute: Susceptibility to NaCl (time to death in 5g/L NaCl, mass) 

Data set #2– “ChillazOG_Remix_TTD_Temperature_logger” information:
Date.Time - logger created Date and time column that gives " YYYY-MM-DD hour:minute:second". Unless opened in excel and then the format is” MM/DD/YY hour:minute:second”.
Temp - logger's temperature reading in Celsius
Date - column that separates out the Date from the Date.Time column in “year-month-day” format.
study - this column indicates if the logger data is from the OG or Remix time to death assay (TTD) study.
trt_temp – this column indicates the temperature that the TTD pool was set; either 11 Celsius or 20 Celsius.
trt – this column indicates which temperature regimes were run in that TTD assay. For the OG study all TTD’s were run at the same time in the same pools. However, the Remix study not all tadpoles reached Gosner stage 25 at the same time and therefore the TTD was run in two blocks (24A, 24B, 18A, 18B and 12A, 12B, 8A, 8B, 5A, 5B). 

Data set #3– “BigChillazOG_TTD” information:
Temp_Trt - this column shows varying temperature regimes the tadpoles experienced while developing. 
TTD_Trt - This column shows if the tadpole was in a NaCl (5 g/L) or control treatment (water only) during the TTD assay.
TTD_Temp_Trt - The TTD was conducted at two different temperatures 20C or 11C. This column indicates which temperature the tadpole was in during the TTD.  
Replicate - This column shows the replicate # (1-16) for each pool temperature x NaCl x TTD_Temp_trt combination. Controls only have 1 - 5. 
Temp_Mean_A - this column shows the average temperature treatment for the pools calculated from the pool temperature loggers for the duration of 8 days.
Temp_Sd_A - this column shows the temperature standard deviation for the pools calculated from the pool temperature loggers for the duration of 8 days. 
Temp_Mean_B - this column shows the average temperature treatment for the pools calculated from the pool temperature loggers for the duration of 8 days + when embryos were moved to room temperature 21.5C to complete development.
Temp_Sd_B - this column shows the temperature standard deviation for the pools calculated from the pool temperature loggers for the duration of 8 days + when embryos were moved to room temperature 21.5C to complete development.
TTD_Hr - this column shows the hour that the tadpole experienced mortality.
Status - this column shows which tadpoles died and which made it to the end of the TTD. 1's represent a death and 0's represent the tadpole made it to the end. NA's represent that the tadpole was removed from the study.
Mass_mg - this column shows mass of tadpoles in mg at time of death for all NaCl treatments and at 72 hrs for all control animals.  
Stage - this column shows stage tadpoles at 72 hrs for all control animals. We did not measure stage of tadpoles in the NaCl treatments and NA are inputted.  

Note: Four replicates out of the 151 should/cannot be used in analyses: (1) B-11C #8: we euthanized (at 20hrs) the animal prior to death by NaCl treatment because there was a plastic piece found in container. (2) B 20C- control #5; B-11C #7: We did not add a tadpole to these experimental units. (3) B-20C #3: We did not record time of death. 

Phase 4: Salt flush (Dataset #3– “BigChillazOG_SaltFlush”): [ZG2.1]
Goal: To test for chronic effects (21 days) of embryonic exposure to different temperature regime treatments from Phase 1. 

Methods: we divided tadpoles (stage 25) from all Phase 1 temperature regimes to three sublethal doses of NaCl (0, 0.5, and 1 g/L NaCl) for 21 days. 

Response variable: We measured feeding behavior and tracked time to death for 21 days. At 21 days, we terminated the experiment and measured tadpole mass, stage, and final survival.

Data set #4– “Big Chillaz OG_Salt flush” information:
Temp_Trt - this column shows varying temperature regimes the tadpoles experienced while developing. The original plan was A received constant 11C temperature and temperature standard deviation increased by 2sd all the way to pool F which was supposed to have an sd of 10. The final temperature means and sd and slightly different than expected and we can use pool temperature loggers to find the true means and sds.
Salt_Trt - the column shows how much chloride each individual was exposed to during the three week salt flush study. The trts are 0, 0.5, and 1 g/L.
Ind - this is the replicate or tadpole individual number. This column ranges from 1-20 for each temperature and salt treatment combination.
Date columns (13-Apr-26:4-May-26) - These columns show feed for every individual that day. A 0 represents the tadpole did not feed and a 1 represents the tadpole did feed. Tadpoles that died during the study had NA's placed in the feeding columns and the day and days after they were found dead. 
Dead_Day - This column shows the day that a tadpole was found dead. Any tadpole that does not have a date survived until the end of the salt flush. 
Dead_Time - This column shows the time that a tadpole was found dead. Any tadpole that does not have a date survived until the end of the salt flush. 

Experiment 2: Big Chillaz Remix (Datasets #1 and #5)- 

Goal: To understand whether there are acute legacy effects of cold temperature variability on tadpole fitness. In this study we also investigated whether timing of exposure to temperature treatments influenced fitness outcomes. 

In this experiment, there are two phases. 

Phase 1: We generated 10 temperature regimes and raised chorus frogs from embryos (Gosner 9) to tadpole stage (Gosner 25) in these regimes. We chose these temperature regimes by first identifying 5 temperatures that chorus frogs encounter during the winter-spring transition (5, 8, 12, 18, and 24℃). Next, we split chorus frog embryos into two groups:
	Embryos in Group A were exposed to the 5 temperature treatments (5, 8, 12, 18, and 24℃) for four days then moved to pools set at 11℃ for 4 days. 
	Embryos in Group B were exposed to 11℃ for 4 days then moved to pools set at the 5 temperature treatments (5, 8, 12, 18, and 24℃) for 4 days. 
	Embryos in Group X were exposed to 11℃ for 8 days. They did NOT experience movement between pools. The goal of this treatment is to (1) evaluate if there is a handling effect associated with moving animals between pools and (2) to evaluate whether chorus frog cohort response to the exact same temperature regimes and methods differed between the Big Chillaz Remix and Big Chillaz OG experiments.
	All embryos were then moved to 21℃ until they reached Gosner 25. 

These temperature treatments resulted in 10 temperature regimes that varied BOTH in magnitude of temperature variability and average temperature. 

The average ± SD for each of the treatments are as follows and were generated using temperature logger data from Dataset #1– “Chillaz OG.Remix.Microcosm_Temperature logger”.
A5= 14.7 ± 6.7℃
A8= 15.1 ± 6.2℃
A12= 16.5 ± 4.7℃
A18= 14.9 ± 2.4℃
A24= 17.9 ± 5.2℃

B5= 14.9 ± 6.5℃
B8= 15.3 ± 6.0℃
B12= 16.4 ± 4.7℃
B18= 14.3 ± 2.5℃
B24= 16.7 ± 5.0℃

X12= 16.5 ± 4.6℃[JH3.1]

Once chorus frogs reached the tadpole stage (Gosner 25), we split tadpoles from each of the 10 Phase 1 temperature treatments into two Phase 2- NaCl Time to Death (TTD) assays: TTD assay pool set at 11℃ and TTD assay pool set at 20℃

Phase 2: NaCl TTD assay (Dataset #5– “BigChillazRemix_TTD”). 

Goal: The goal of this TTD assay is to evaluate relative tolerance of tadpoles reared in the different temperature regime treatments from Phase 1. 

Methods: To do this, we exposed tadpoles (Stage 25) from all Phase 1 temperature regimes to a lethal dose of NaCl (5 g/L). We split tadpoles from each of the 10 Phase 1 temperature treatments into two Phase 2- NaCl Time to Death (TTD) assays: TTD assay pool set at 11℃ and TTD assay pool set at 20℃.

Response variables: Acute: Susceptibility to NaCl (time to death in 5g/L NaCl, mass).

Data set #5– “BigChillazRemix_TTD” information:

Temp_Trt - this column shows the temperature regime treatment that the tadpoles received during embryonic development. 
TTD_Temp_Trt - The TTD was conducted at two different temperatures 20C or 11C. This column indicates which temperature the tadpole was in during the TTD.  
Exposure - this column shows when the tadpoles received the constant temperature pulse early or later in development.
TTD_Trt - This column shows if the tadpole was in a NaCl or control treatment (water only)
Replicate - This column shows the replicate # for each pool temperature x NaCl x TTD_Temp_trt combination. Controls only have 1 - 5.
Temp_Mean_A - this column shows the average temperature treatment for the pools calculated from the pool temperature loggers for the duration of 8 days.
Temp_Sd_A - this column shows the temperature standard deviation for the pools calculated from the pool temperature loggers for the duration of 8 days. 
Temp_Mean_B - this column shows the average temperature treatment for the pools calculated BY JESS [JH4.1]from the pool temperature loggers for the duration of 8 days 
Temp_Sd_B - this column shows the temperature standard deviation for the pools calculated BY JESS from the pool temperature loggers for the duration of 8 days 
TTD_Hr - this column shows the hour that the tadpole was found dead
Status - this column shows which tadpoles died and which made it to the end of the TTD. 1's represent a death and 0's represent the tadpole made it to the end. NA's represent that the tadpole was removed from the study.
Mass_mg - this column shows mass of tadpoles in mg at time of death for all NaCl treatments and at 72 hrs for all control animals.  
Stage - this column shows stage tadpoles at 72 hrs for all control animals. We did not measure stage of tadpoles in the NaCl treatments and NA are inputted.  

Note: (1) Five replicates that were supposed to be in the 20C TTD temperature were placed in the 11C TTD temperature (A8- 20C #7, A8- 20C #14, A5- 20C #1, A5- 20C #11, B8- 20C #14). They are marked as NA in the datafile under these replicate names and are reported in here: A8- 11C #16, A8- 11C #17, A5- 11C #14, A5- 11C #15, B8- 11C #16. (2) A18 20C- #11: We did not add a tadpole to these experimental units.

Experiment 2: Lil Chillaz Remix (Datasets #1 and #6)- 

Goal: To understand whether embryonic exposure to different cold temperature variability treatments (high variability vs. low variability) influences tadpole survival and whether the effects of temperature treatments on tadpole survival had cascading ecological consequences on algal (periphyton and phytoplankton) communities. In this experiment, there are two phases.

Phase 1: We generated two temperature regimes and raised chorus frogs from embryos to tadpole stage to these regimes. The goal of these temperature treatments was to hold average temperatures constant (16℃) but manipulate temperature variability experienced by embryos. The average ± SD for each of the treatments are as follows and were generated using temperature logger data from Dataset #1– “ChillazOG_Remix_Microcosm_Temperature logger”

High = 16.1 ± 7.2℃
Low = 16.3 ± 5.4℃[JH5.1]

Phase 2: Once chorus frogs reached the tadpole stage (Gosner 25), we divided tadpoles (stage 25) from all Phase 1 temperature regimes to microcosms with no NaCl or a sublethal doses of NaCl (0.607 g/L NaCl) for 30 days. All microcosms were set up the same way using lab protocols and include leaf litter, periphyton and phytoplankton communities seeded from natural ponds. 

Response variables: We measured tadpole survival and periphyton abundance at two time points during the experiment using destructive sampling (mid point and end). We measured phytoplankton abundance and other water quality measurements using a YSI sonde at regular intervals throughout the experiment. At 30 days, we terminated the experiment and measured tadpole mass, stage, and final survival.


Dataset #6– “LilChillaz_Microcosms_Water_quality_Phyto_Periphyton_Tadpole” information:

Bucket_location- This column is the bucket identifier. Each bucket has a unique bucket location and bucket identifier. Repeated values indicate that this bucket was measured multiple times. 
Temp_variability_trt - This column shows if the microcosm had tadpoles that were in the high variability or low variability. Background indicates that no tadpoles were in this microcosm.
NaCl - This column shows if the microcosm had salt (1g/L of NaCl) or no salt
date - This column shows the date that the microcosm was sampled in YYYY-MM-DD format
day_since_start - This column shows the number of days since the microcosms were started. Defined as 4/14/25 the day tadpoles (high variability treatment) were first added.
destructive_sample- This column shows whether the microcosm was sampled destructively (1) or non-destructively (0) at that sampling time. Destructive sampling includes data in starting_density, ending_density, pre-filter_mass_g, post-filter_periphyton_mass_g, tadpole survival, and periphyton_mass_mg columns as well as water quality metrics and phytoplankton (chl-a).
temp_C - temperature (C) on the day/time of the microcosm takedown
mmHg - pressure (mmHg) on the day/time of the microcosm takedown
DO_percent - percentage of dissolved oxygen (%) on the day/time of the microcosm takedown. This column needs to be adjusted/recalculated if it is going to be used.
DO_mg.l - dissolved oxygen (mg/L) on the day/time of the microcosm takedown.
SPC_ug.cm - specific conductivity on the day/time of the microcosm takedown.
pH - pH on the day/time of the microcosm takedown.
Chl_ug.l - chlorophyll-a levels on the day/time of the microcosm takedown.
Note_Instrument - any notes or observations made about the microcosm
starting_density - starting tadpole numbers in the microcosms. All are 8 unless the microcosm does not contain any tadpoles.
ending_density - the number of tadpoles found alive at the microcosm takedown
pre-filter_mass_g - the mass (g) of the filter before periphyton was filtered through
post-filter_periphyton_mass_g - the mass (g) of the filter after periphyton was filtered through
tadpole survival- This column shows percent of tadpoles that survived until takedown of bucket. This is calculated = ending_density /starting_density*100
periphyton_mass_mg- This column shows periphyton mass at takedown of bucket. This is calculated = post-filter_periphyton_mass_g - pre-filter_mass_g*1000 
destructive_notes- any notes or observations made about the destructive sampling of the microcosm

Note: We terminated the experiment on 5/15/25 (two destructive sampling events) because there are too few replicates in the low variability treatment where tadpoles survived. However, we continued collecting water quality and phytoplankton data until 5/21/25.[JH6.1]

For the  day_since_start column- Tadpoles from low variability treatment and high variability treatments were added on different dates to ensure they entered microcosms at the same developmental stage. Tadpoles from high variability treatments were added on 5/14/25 and tadpoles from low variability treatments on 5/17/25. Therefore, the first sampling date for high variability tadpoles (2025-04-16) is 2 days since tadpole addition. However, because we sampled all microcosms on the same day, the first sampling date for the low variability treatments (2025-04-16) technically is “-1” days since low variability treatment tadpole addition. We report this as day 0 for simplicity.  


RawLoggerData Folder

Temperature loggers were placed in pools at temperatures developed in the different temperature regimes described above. Additionally, TTD’s were conducted in pools at either 11C or 20C and temperature loggers were placed in these pools to ensure temperatures were reached. Below are the names of the files and which study they belong too. Additionally, in the Rscripts folder, the file Spring2026SaltFlush_Temperatures.R contains code where these raw logger data were cleaned put together.

Lil Chillaz
ChorusFrogHighVarabilityTemp_Pool_13Apr25.csv
ChorusFrogLowVarabilityTemp_Pool_13Apr25.csv

Big Chillaz OG
PoolA.csv
PoolB.csv
PoolC.csv
PoolD.csv
PoolE.csv
PoolF.csv

OG11C_TTD_16Apr26.csv (TTD)
OG20C_TTD_16Apr26.csv (TTD)

Big Chillaz Remix
Constant11C_C_24Apr26.csv 
Pulse5C_A_24Apr26.csv
Remix5C_B_24Apr26.csv
Remix8C_A_24Apr26.csv
Remix8C_B_24Apr26.csv
Remix12C_A_24Apr26.csv
Remix12C_B_24Apr26.csv
Remix18C_A_24Apr26.csv
Remix18C_B_24Apr26.csv
Remix24C_A_24Apr26.csv
Remix24C_B_24Apr26.csv

RemixTTD_11C_4May26.csv (TTD)
RemixTTD_20C_4May26.csv (TTD)

