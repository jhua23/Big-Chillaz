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
# NOTE: Bucket-level mean mass is computed separately, below, from lc.mass
# directly, and joined in at the bucket level only (df_mass_bucket).
lc = read_csv('Data/LilChillaz_Microcosms_Water_quality_Phyto_Periphyton_Tadpole.csv') |>
  group_by(Temp_variability_trt, Bucket_location, date) |> # get rid of replicate samples
  summarise_all(first)

# 3. Data Cleaning and Merging ----

# Clean Microcosm Dataset
# - Keep only High and Low variability treatments (ignore Background)
# - Keep only destructive sampling rows (destructive_sample == 1)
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
  ) |> 
  mutate(mean_mass_mg = mean_mass * 1000)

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
  geom_point(aes(x = day_since_start, y = mean_mass_mg, col = Temp_variability_trt)) +
  facet_wrap(~NaCl)

summary(lm(mean_mass_mg ~ day_since_start + Temp_variability_trt, data = df_sem))

# 4. Formulate the SEM Model ----
# We use lavaan syntax. The model represents the hypothesized cascade:
# - High_var and NaCl affect tadpole mean_mass_mg and ending_density.
# - Tadpole size (mean_mass_mg) and survival (ending_density) affect periphyton mass.
# - Periphyton mass affects water-column Chlorophyll-a (Chl_ug.l).
# - We include day_since_start as a control covariate for all endogenous variables 
#   because destructive sampling occurred at three different time points.
# - We also include NaCl as a direct predictor for periphyton and Chl to control
#   for direct chemical/salt effects.

sem_model <- '
  # 1. Tadpole size and survival (effects of treatments & time)
  mean_mass_mg ~ a1*High_var + a2*NaCl + a3*day_since_start
  ending_density ~ b1*High_var + b2*NaCl + b3*day_since_start

  # 2. Periphyton biomass (effects of grazing & treatments & time)
  periphyton_mass_mg ~ c1*mean_mass_mg + c2*ending_density + c3*NaCl + c4*day_since_start

  # 3. Phytoplankton / Chlorophyll-a (effects of grazing & treatments & time)
  Chl_ug.l ~ d1*periphyton_mass_mg + d2*NaCl + d3*day_since_start

  # 4. Covariance between mediator residuals
  # (accounting for shared unmeasured factors affecting survival and size)
  mean_mass_mg ~~ ending_density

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
# to handle the missing mean_mass_mg values for buckets where ending_density was 0.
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
# Built live from the fitted model below 
std_sol <- standardizedSolution(fit) |> dplyr::filter(op == "~")

report_path <- function(lhs_var, rhs_var) {
  row <- std_sol[std_sol$lhs == lhs_var & std_sol$rhs == rhs_var, ]
  sig <- if (row$pvalue < 0.05) "significant" else "not significant"
  p_str <- if (row$pvalue < 0.001) "p < 0.001" else sprintf("p = %.3f", row$pvalue)
  sprintf("   - %s -> %s: Std.all = %.3f (%s, %s)\n", rhs_var, lhs_var, row$est.std, p_str, sig)
}

cat(
  "1. Hypothesis check: Do High Variability tadpoles grow bigger?\n",
  report_path("mean_mass_mg", "High_var"),
  report_path("mean_mass_mg", "NaCl"),
  report_path("mean_mass_mg", "day_since_start"),
  "\n",

  "2. Hypothesis check: Do High Variability tadpoles survive better?\n",
  report_path("ending_density", "High_var"),
  report_path("ending_density", "NaCl"),
  report_path("ending_density", "day_since_start"),
  "\n",

  "3. Hypothesis check: Do larger/more tadpoles reduce periphyton biomass?\n",
  report_path("periphyton_mass_mg", "mean_mass_mg"),
  report_path("periphyton_mass_mg", "ending_density"),
  report_path("periphyton_mass_mg", "NaCl"),
  report_path("periphyton_mass_mg", "day_since_start"),
  "\n",

  "4. Hypothesis check: Does reduced periphyton increase phytoplankton (Chl-a)?\n",
  report_path("Chl_ug.l", "periphyton_mass_mg"),
  report_path("Chl_ug.l", "NaCl"),
  report_path("Chl_ug.l", "day_since_start")
)
