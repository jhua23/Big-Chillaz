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
########################### Load little chillaz mass data ###########################
lc.mass = read_csv('Data/lilchillaz_mass_take downs.csv') |> 
  rename(Bucket_location = bucket, date_mass = date) |> 
  mutate(Bucket_location = as.numeric(Bucket_location)) |> 
  mutate(mass_g = if_else(mass_g > 0.25, mass_g/10, mass_g))

########################### Load little chillaz data ###########################
lc = read_csv('Data/LilChillaz_Microcosms_Water_quality_Phyto_Periphyton_Tadpole.csv') |> 
  group_by(Temp_variability_trt, Bucket_location, date) |> # get rid of replicate samples
  summarise_all(first) |> 
  left_join(lc.mass)

# 3. Data Cleaning and Merging ----

# Clean Microcosm Dataset
# - Keep only High and Low variability treatments (ignore Background)
# - Keep only destructive sampling rows (destructive_sample == 1)
# - Exclude the day 31 record for Bucket 28. This was a premature periphyton tile
#   sampling where tadpoles were NOT measured; the actual destructive sampling 
#   for Bucket 28 occurred on day 42.
df_micro_clean <- lc %>%
  filter(Temp_variability_trt %in% c("High", "Low"), destructive_sample == 1) %>%
  filter(!(Bucket_location %in% c(28, 56, 139)))

# Clean and Aggregate Tadpole Mass Dataset
# - Compute bucket-level mean mass and mean snout-vent length (SVL)
df_mass_bucket <- lc.mass %>%
  group_by(Bucket_location) %>%
  summarize(
    mean_mass = mean(mass_g, na.rm = TRUE),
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
  nodeLabels = lavaan::lavNames(fit)
)


# Loading custom plotting function
source('src/functions/ggSEM.r')

p.sem = gg_sem(fit) +
  theme(legend.position = 'none'); p.sem

# 6. Print Detailed Summary ----
summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)

#=============================== INTERPRETATION SUMMARY =======================================
# Variability increases tadpole size and survival, which strongly suppresses periphyton, 
# but this does not cascade into chla changes, which are instead controlled by salinity and time.

cat(
  "1. Hypothesis check: Do High Variability tadpoles grow bigger?\n",
  "   - Path High_var -> mean_mass (a1): p < 0.001 (Highly Significant, positive).\n",
  "   - High variability significantly increases mean tadpole mass (Std.all = 0.454).\n",
  "   - NaCl has a significant negative effect on mass (Std.all = -0.235).\n",
  "   - Day since start is also weakly positive and significant (Std.all = 0.160).\n\n",
  
  "2. Hypothesis check: Do High Variability tadpoles survive better?\n",
  "   - Path High_var -> ending_density (b1): p < 0.001 (Highly Significant, positive).\n",
  "   - High variability significantly increases ending density (Std.all = 0.356).\n",
  "   - NaCl also increases density (Std.all = 0.174), while time strongly decreases it (Std.all = -0.552).\n\n",
  
  "3. Hypothesis check: Do larger/more tadpoles reduce periphyton biomass?\n",
  "   - Path mean_mass -> periphyton_mass_mg (c1): p < 0.001 (Highly Significant, negative).\n",
  "   - Path ending_density -> periphyton_mass_mg (c2): p < 0.001 (Highly Significant, negative).\n",
  "   - Both increased tadpole size and density strongly reduce periphyton biomass.\n",
  "   - Strongest effect is from ending density (Std.all = -0.449), followed by mean mass (Std.all = -0.200).\n",
  "   - NaCl is not significant for periphyton (p = 0.358).\n",
  "   - Time has a strong negative effect on periphyton (Std.all = -0.669).\n\n",
  
  "4. Hypothesis check: Does reduced periphyton increase phytoplankton (Chl-a)?\n",
  "   - Path periphyton_mass_mg -> Chl_ug.l (d1): p = 0.413 (Not Significant).\n",
  "   - There is no evidence that periphyton suppression directly releases phytoplankton growth.\n",
  "   - Instead, Chl-a is strongly driven by NaCl (Std.all = 0.493) and time (Std.all = 0.472),\n",
  "     both highly significant positive effects.\n"
)