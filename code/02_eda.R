
# =============================================================================
# 02_eda.R  --  Exploratory plots
# Requires: 01_load_clean.R (data frame `doe`)
# Output:   figures/main_effects.png
#           figures/interaction_plots.png
#           figures/run_order.png
# =============================================================================

if (!exists("doe")) source("code/01_load_clean.R")
dir.create("figures", showWarnings = FALSE)

# Helper: draw a plot to a PNG in figures/ AND to the RStudio Plots pane
save_png <- function(file, plot_fun, width = 1200, height = 900) {
  png(file.path("figures", file), width = width, height = height, res = 130)
  plot_fun()
  dev.off()
  plot_fun()                      # redraw on screen
}

# Readable axis labels for each factor
factor_labels <- c(hook_f    = "Hook Position (pin #)",
                   tension_f = "Tension Pin (pin #)",
                   stop_f    = "Stop Angle Pin (pin #)",
                   arm_f     = "Arm Angle (deg)")

# ---- 1. Main-effect boxplots ------------------------------------------------
# One boxplot per factor; red diamonds mark the level means.
# A big shift between the two boxes suggests a strong main effect.
plot_main_effects <- function() {
  op <- par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1))
  on.exit(par(op))
  for (f in names(factor_labels)) {
    boxplot(doe$distance ~ doe[[f]],
            xlab = factor_labels[f], ylab = "Distance",
            main = paste("Distance by", factor_labels[f]),
            col = "grey90")
    points(1:2, tapply(doe$distance, doe[[f]], mean),
           pch = 18, cex = 1.8, col = "red")
  }
}
save_png("main_effects.png", plot_main_effects)

# ---- 2. Interaction plots (all six two-factor pairs) ------------------------
# Non-parallel lines indicate the effect of one factor depends on the other.
plot_interactions <- function() {
  pairs <- combn(names(factor_labels), 2)
  op <- par(mfrow = c(2, 3), mar = c(4.5, 4.5, 3, 1))
  on.exit(par(op))
  for (i in seq_len(ncol(pairs))) {
    x  <- pairs[1, i]
    tr <- pairs[2, i]
    interaction.plot(x.factor = doe[[x]], trace.factor = doe[[tr]],
                     response = doe$distance,
                     xlab = factor_labels[x], ylab = "Mean distance",
                     trace.label = sub(" \\(.*", "", factor_labels[tr]),
                     main = paste(sub(" \\(.*", "", factor_labels[x]), "x",
                                  sub(" \\(.*", "", factor_labels[tr])),
                     type = "b", pch = c(16, 17), lwd = 2,
                     col = c("steelblue", "firebrick"))
  }
}
save_png("interaction_plots.png", plot_interactions, width = 1600, height = 1000)

# ---- 3. Distance vs. run order ----------------------------------------------
# Checks for drift over the session (e.g., rubber band fatigue).
plot_run_order <- function() {
  o <- order(doe$run_order)
  plot(doe$run_order[o], doe$distance[o], type = "b", pch = 16,
       xlab = "Run order", ylab = "Distance",
       main = "Distance vs. Run Order")
  abline(lm(distance ~ run_order, data = doe), col = "red", lty = 2)
}
save_png("run_order.png", plot_run_order, width = 1200, height = 700)

cat("EDA figures saved to figures/\n")