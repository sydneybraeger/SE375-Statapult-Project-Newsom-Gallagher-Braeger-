
# =============================================================================
# 01_load_clean.R
# SE375 DOE Project -- Statapult Screening Experiment
#
# Purpose: Read the coded Lesson 28 data sheet (-1/+1 settings in run order),
#          and build two versions of each factor:
#            * a coded -1/+1 numeric (for effect estimates and regression)
#            * a labeled factor in real units (for aov() and plots)
#
# Coding (from our design diagram):
#   Factor            Low (-1)   High (+1)
#   Hook Position     #3         #1
#   Tension Pin       #3         #1
#   Stop Angle Pin    #3         #5
#   Arm Angle         160 deg    175 deg
#   Projectile        fixed: Smooth
#
# Design:  2^4 full factorial, 2 replicates, n = 32, randomized run order.
#
# Run from the repo root:  source("code/01_load_clean.R")
# Output:  data/statapult_doe_clean.csv and the data frame `doe` in memory
# =============================================================================

raw_path   <- "data/statapult_doe_coded.csv"
clean_path <- "data/statapult_doe_clean.csv"

# ---- Read the coded sheet ---------------------------------------------------
# fileEncoding handles the invisible byte-order mark Excel adds to CSVs;
# strip.white removes stray spaces (e.g., "smooth ")
raw <- read.csv(raw_path, check.names = FALSE, stringsAsFactors = FALSE,
                fileEncoding = "UTF-8-BOM", strip.white = TRUE)
names(raw) <- trimws(names(raw))
raw <- raw[!is.na(raw[["Run"]]), ]            # drop any blank rows from Excel

# ---- Coded -1/+1 columns ----------------------------------------------------
doe <- data.frame(
  run_order  = raw[["Run"]],
  A_hook     = raw[["Hook Position"]],
  B_tension  = raw[["Tension Pin"]],
  C_stop     = raw[["Stop Angle Pin"]],
  D_arm      = raw[["Arm Angle"]],
  replicate  = factor(raw[["Replicate"]]),
  projectile = tolower(raw[["Projectile"]]),
  distance   = raw[["Distance"]]
)

# ---- Real-unit settings (decoded from -1/+1) --------------------------------
doe$hook      <- ifelse(doe$A_hook    == 1, "1", "3")
doe$tension   <- ifelse(doe$B_tension == 1, "1", "3")
doe$stop_pin  <- ifelse(doe$C_stop    == 1, "5", "3")
doe$arm_angle <- ifelse(doe$D_arm     == 1, 175, 160)

# ---- Labeled factors (low level listed first) -------------------------------
doe$hook_f    <- factor(doe$hook,      levels = c("3", "1"))
doe$tension_f <- factor(doe$tension,   levels = c("3", "1"))
doe$stop_f    <- factor(doe$stop_pin,  levels = c("3", "5"))
doe$arm_f     <- factor(doe$arm_angle, levels = c(160, 175))

# ---- Sanity checks ----------------------------------------------------------
stopifnot(nrow(doe) == 32, !any(is.na(doe$distance)))
stopifnot(all(unlist(doe[, c("A_hook", "B_tension", "C_stop", "D_arm")])
              %in% c(-1, 1)))
stopifnot(length(unique(doe$projectile)) == 1)   # projectile held fixed

# Balanced design: every one of the 16 combinations appears exactly twice
combo_counts <- table(interaction(doe$hook_f, doe$tension_f,
                                  doe$stop_f, doe$arm_f))
stopifnot(length(combo_counts) == 16, all(combo_counts == 2))

# Coded columns should be orthogonal (all off-diagonal correlations = 0)
stopifnot(all(abs(cor(doe[, c("A_hook", "B_tension", "C_stop", "D_arm")])
                  [upper.tri(diag(4))]) < 1e-12))

# ---- Save -------------------------------------------------------------------
write.csv(doe, clean_path, row.names = FALSE)
cat("Loaded", nrow(doe), "shots; design is balanced and orthogonal.\n")
cat("Clean data written to", clean_path, "\n")

