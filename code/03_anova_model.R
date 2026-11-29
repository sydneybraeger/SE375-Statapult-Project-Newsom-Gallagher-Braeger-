# =============================================================================
# 03_anova_model.R  --  Screening ANOVA, effect estimates, assumption checks
# Requires: `doe` from 01_load_clean.R
# =============================================================================

if (!exists("doe")) source("code/01_load_clean.R")

# ---- TODO 1: Fit the full model ---------------------------------------------
# With 2 replicates you have pure-error df, so you can fit the full 2^4 model
# (all main effects + all interactions).
# Question: how many error degrees of freedom will that model have? (32 - ?)
#
full_model <- aov(distance ~ hook_f * tension_f * stop_f * arm_f, data = doe)
summary(full_model)


# ---- TODO 2: Effect estimates -----------------------------------------------
# Using the coded columns (A_hook, B_tension, C_stop, D_arm), an effect is
#   mean(distance at +1) - mean(distance at -1)
# Question: how does an effect relate to the lm() coefficient on a -1/+1 column?


# ---- TODO 3: Reduced model --------------------------------------------------
# Drop non-significant terms (keep hierarchy: if an interaction stays, its
# main effects stay). Justify your alpha.


# ---- TODO 4: Residual diagnostics -------------------------------------------
# Check normality (QQ plot / Shapiro-Wilk), constant variance (residuals vs.
# fitted), and independence (residuals vs. run_order). Save to figures/.
