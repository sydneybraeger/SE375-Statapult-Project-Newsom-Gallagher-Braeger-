# =============================================================================
# 01_load_clean.R
# SE375 DOE Project -- Statapult Screening Experiment
#
# Purpose: Read the raw Lesson 28 data, clean the factor labels, and build
#          two versions of each factor:
#            * a labeled factor (for aov(), boxplots, interaction plots)
#            * a coded -1/+1 numeric (for effect estimates and regression)
#
# Design:  2^4 full factorial, 2 replicates, n = 32, randomized run order.
#          Projectile held fixed (Smooth).
#
# Run from the repo root:  source("code/01_load_clean.R")
# Output:  data/statapult_doe_clean.csv and the data frame `doe` in memory
# =============================================================================

raw_path   <- "data/statapult_doe_raw.csv"
clean_path <- "data/statapult_doe_clean.csv"

# ---- Read raw data ----------------------------------------------------------
# check.names = FALSE keeps the original column headers (they contain spaces)
raw <- read.csv(raw_path, check.names = FALSE, stringsAsFactors = FALSE,
                fileEncoding = "UTF-8-BOM")  # Excel CSV export adds a BOM

# ---- Rename columns to syntax-friendly names --------------------------------
doe <- data.frame(
  shot       = raw[["Shot"]],
  run_order  = raw[["Run"]],
  hook       = raw[["Hook Position"]],
  tension    = raw[["Tension Pin"]],
  stop_pin   = raw[["Stop Angle Pin"]],
  arm_angle  = raw[["Arm Angle"]],
  replicate  = raw[["Replicate"]],
  projectile = raw[["Projectile"]],
  distance   = raw[["Distance"]]
)

# ---- Clean pin labels ("#3" -> "3") -----------------------------------------
strip_hash <- function(x) sub("^#", "", trimws(x))
doe$hook     <- strip_hash(doe$hook)
doe$tension  <- strip_hash(doe$tension)
doe$stop_pin <- strip_hash(doe$stop_pin)

# ---- Labeled factors --------------------------------------------------------
# Level order matters: the FIRST level is the "low" (-1) setting in the coding.
doe$hook_f    <- factor(doe$hook,      levels = c("1", "3"))
doe$tension_f <- factor(doe$tension,   levels = c("1", "3"))
doe$stop_f    <- factor(doe$stop_pin,  levels = c("3", "5"))
doe$arm_f     <- factor(doe$arm_angle, levels = c(160, 175))
doe$replicate <- factor(doe$replicate)

# ---- Coded -1/+1 columns ----------------------------------------------------
code_pm1 <- function(f) ifelse(as.integer(f) == 1, -1, 1)
doe$A_hook    <- code_pm1(doe$hook_f)
doe$B_tension <- code_pm1(doe$tension_f)
doe$C_stop    <- code_pm1(doe$stop_f)
doe$D_arm     <- code_pm1(doe$arm_f)

# ---- Sanity checks ----------------------------------------------------------
stopifnot(nrow(doe) == 32, !any(is.na(doe$distance)))

# Balanced design: every one of the 16 combinations should appear exactly twice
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
