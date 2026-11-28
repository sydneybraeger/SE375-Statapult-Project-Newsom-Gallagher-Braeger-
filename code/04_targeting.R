# =============================================================================
# 04_targeting.R  --  Targeting solution and Lesson 29 results
# Requires: `doe` from 01_load_clean.R and your reduced model from 03
# =============================================================================

if (!exists("doe")) source("code/01_load_clean.R")

target_distance <- NA   # TODO: your assigned target (same units as Distance)

# ---- TODO 1: Prediction model -----------------------------------------------
# Fit lm() on the significant terms. Use predict(..., interval = "prediction")
# to score every one of the 16 settings against the target.
# Question: why a PREDICTION interval rather than a confidence interval here?


# ---- TODO 2: Pick settings --------------------------------------------------
# Choose the setting whose predicted mean is closest to the target AND whose
# interval is narrow. Arm angle is the only continuous knob -- could you
# interpolate between 160 and 175? What assumption does that require?


# ---- TODO 3: Lesson 29 results ----------------------------------------------
# Record your three targeting shots in data/targeting_shots.csv and compare
# their mean to the target and to your prediction interval.
