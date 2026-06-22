# ==============================================================================
# Structural Equation Modeling (SEM) Analysis for Lil Chillaz Microcosms
#
# Hypothesis tested:
#   High Variability -> Bigger Tadpoles & Better Survival ->
#   Higher grazing pressure (Lower Periphyton) -> Higher Phytoplankton (Chlorophyll-a)
# ==============================================================================

# 1. Load Required Libraries ----
# Ensure lavaan and dplyr are installed: install.packages(c("lavaan", "dplyr"))
library(dplyr)
library(lavaan)
library(tidyverse)
library(semPlot)

# 2. Load Datasets ----
# Verify paths relative to the project root
file_microcosm <- 'Data/LilChillaz_Microcosms_Water_quality_Phyto_Periphyton_Tadpole.csv'
file_mass <- 'Data/lilchillaz_mass_NEEDS_VERIFICATION.csv'

df_micro <- read_csv(file_microcosm) 
df_mass <- read_csv(file_mass)

cat("Loaded microcosm water quality dataset: ", nrow(df_micro), " rows.\n")
cat("Loaded individual tadpole mass dataset: ", nrow(df_mass), " rows.\n\n")

# 3. Data Cleaning and Merging ----

# Clean Microcosm Dataset
# - Keep only High and Low variability treatments (ignore Background)
# - Keep only destructive sampling rows (destructive_sample == 1)
# - Exclude the day 31 record for Bucket 28. This was a premature periphyton tile
#   sampling where tadpoles were NOT measured; the actual destructive sampling 
#   for Bucket 28 occurred on day 42.
df_micro_clean <- df_micro %>%
  filter(Temp_variability_trt %in% c("High", "Low"), destructive_sample == 1) %>%
  filter(!(Bucket_location %in% c(28, 56, 139))) |> 
  group_by(Temp_variability_trt, Bucket_location, day_since_start) |> # get rid of replicate samples
  summarise_all(first)


# Clean and Aggregate Tadpole Mass Dataset
# - Compute bucket-level mean mass and mean snout-vent length (SVL)
df_mass_bucket <- df_mass %>%
  group_by(Bucket_location) %>%
  summarize(
    mean_mass = mean(Mass, na.rm = TRUE),
    mean_svl = mean(SVL, na.rm = TRUE),
    tadpoles_measured = n(),
    .groups = 'drop'
  )

# Merge Datasets
# Left join to preserve all destructive sample rows. Buckets with 0 surviving
# tadpoles will have NA for mean_mass and mean_svl (which is handled by FIML in SEM).
df_sem <- left_join(df_micro_clean, df_mass_bucket, by = "Bucket_location") %>%
  mutate(
    # Recode treatments as numeric dummy variables
    High_var = ifelse(Temp_variability_trt == "High", 1, 0),
    NaCl = as.numeric(NaCl)
  )

# Check mass relationship
ggplot(df_sem) +
  geom_point(aes(x = day_since_start, y = mean_mass, col = Temp_variability_trt)) +
  facet_wrap(~NaCl)

summary(lm(mean_mass ~ day_since_start + Temp_variability_trt, data = df_sem))

# 4. Formulate the SEM Model ----
# We use lavaan syntax. The model represents the hypothesized cascade:
# - High_var and NaCl affect tadpole mean_mass and ending_density.
# - Tadpole size (mean_mass) and survival (ending_density) affect periphyton mass.
# - Periphyton mass affects water-column Chlorophyll-a (Chl_ug.l).
# - We include day_since_start as a control covariate for all endogenous variables 
#   because destructive sampling occurred at three different time points.
# - We also include NaCl as a direct predictor for periphyton and Chl to control
#   for direct chemical/salt effects.

sem_model <- '
  # 1. Tadpole size and survival (effects of treatments & time)
  mean_mass ~ a1*High_var + a2*NaCl + a3*day_since_start
  ending_density ~ b1*High_var + b2*NaCl + b3*day_since_start

  # 2. Periphyton biomass (effects of grazing & treatments & time)
  periphyton_mass_mg ~ c1*mean_mass + c2*ending_density + c3*NaCl + c4*day_since_start

  # 3. Phytoplankton / Chlorophyll-a (effects of grazing & treatments & time)
  Chl_ug.l ~ d1*periphyton_mass_mg + d2*NaCl + d3*day_since_start

  # 4. Covariance between mediator residuals
  # (accounting for shared unmeasured factors affecting survival and size)
  mean_mass ~~ ending_density

  # 5. Defined parameters for indirect mediation pathways
  # Indirect effect of High Variability on Periphyton via Tadpole Survival:
  ind_var_surv_peri := b1 * c2
  
  # Indirect effect of High Variability on Periphyton via Tadpole Size:
  ind_var_mass_peri := a1 * c1
  
  # Total indirect effect of High Variability on Periphyton:
  ind_var_total_peri := (b1 * c2) + (a1 * c1)
'

# 5. Fit the SEM Model ----
cat("Fitting the SEM model in lavaan...\n")

# Note: We use missing = "FIML" (Full Information Maximum Likelihood)
# to handle the missing mean_mass values for buckets where ending_density was 0.
# This prevents dropping these dead buckets, which contain crucial survival information.
fit <- sem(sem_model, data = df_sem, missing = "FIML")

# Visualize SEM 
semPaths(
  fit,
  what = "std",          # standardized coefficients
  whatLabels = "std",
  layout = "tree",
  edge.label.cex = 1.1,
  sizeMan = 8,
  residuals = FALSE,
  intercepts = FALSE,
  # nodeLabels = lavaan::lavNames(fit)
)

dddlavaan::lavNames(fit)

# 6. Print Detailed Summary ----
summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)

#=============================== INTERPRETATION SUMMARY =======================================

cat(
  "1. Hypothesis check: Do High Variability tadpoles grow bigger?\n",
  "   - Path High_var -> mean_mass (a1): p = 0.711 (Not Significant).\n",
  "   - Note: The apparent raw positive correlation is due to a sampling day offset\n",
  "     (High var buckets were sampled 3 days later in each phase than Low var).\n",
  "     When controlling for day_since_start, there is no treatment effect on size.\n\n",
  
  "2. Hypothesis check: Do High Variability tadpoles survive better?\n",
  "   - Path High_var -> ending_density (b1): p < 0.001 (Highly Significant, positive).\n",
  "   - High variability significantly increases tadpole survival by ~2.67 individuals.\n\n",
  
  "3. Hypothesis check: Do bigger/more tadpoles eat more periphyton?\n",
  "   - Path ending_density -> periphyton_mass_mg (c2): p < 0.001 (Highly Significant, negative).\n",
  "   - Path mean_mass -> periphyton_mass_mg (c1): p = 0.050 (Significant, negative).\n",
  "   - Both higher survival and larger tadpole size lead to lower periphyton mass.\n",
  "   - Indirect effect of High Variability on periphyton via survival (ind_var_surv_peri):\n",
  "     Estimate = -0.743 (p = 0.001, Significant). Variability successfully reduced\n",
  "     periphyton biomass indirectly by keeping more tadpoles alive to graze!\n\n",
  
  "4. Hypothesis check: Does lower periphyton allow more Chl to grow?\n",
  "   - Path periphyton_mass_mg -> Chl_ug.l (d1): p = 0.516 (Not Significant).\n",
  "   - There is no significant evidence in this dataset that periphyton grazing\n",
  "     releases phytoplankton (Chl) growth. Instead, Chl-a is strongly predicted\n",
  "     directly by NaCl treatment (p < 0.001) and day_since_start (p < 0.001).\n"
)


