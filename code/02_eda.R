# =============================================================================
# 02_eda.R  --  Exploratory plots
# Requires: 01_load_clean.R has been run (data frame `doe` exists)
# Saves all figures to figures/ so the README screenshots are reproducible
# =============================================================================

if (!exists("doe")) source("code/01_load_clean.R")

# Helper: open a PNG device, run plotting code, close the device
save_png <- function(file, expr, width = 900, height = 600) {
  png(file.path("figures", file), width = width, height = height, res = 120)
  on.exit(dev.off())
  expr
}

# ---- TODO 1: Main-effect boxplots -------------------------------------------
# Make one boxplot of distance per factor (hook_f, tension_f, stop_f, arm_f).
# Hint: par(mfrow = c(2, 2)) puts four plots on one figure.
# Question: just from looking, which factor seems to shift distance the most?


# ---- TODO 2: Interaction plots ----------------------------------------------
# Use interaction.plot(x.factor, trace.factor, response) for the six
# two-factor pairs. Non-parallel lines suggest an interaction.
# Question: which pairs look the least parallel?


# ---- TODO 3 (optional): Distance vs. run order ------------------------------
# plot(doe$run_order, doe$distance) -- any drift over the session (band wear)?
