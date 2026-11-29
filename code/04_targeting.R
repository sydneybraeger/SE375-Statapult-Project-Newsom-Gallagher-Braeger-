# =============================================================================
# 04_targeting.R  --  Targeting solution and Lesson 29 results
# Requires: 01_load_clean.R (`doe`)
# Output:   output/targeting_table.csv, output/targeting_solutions.csv,
#           figures/targeting_prediction.png,
#           figures/targeting_results.png (once Lesson 29 shots are entered)
# =============================================================================

if (!exists("doe")) source("code/01_load_clean.R")
if (!exists("save_png")) source("code/02_eda.R")
dir.create("output", showWarnings = FALSE)

target_distance <- 105   # assigned target distance

# ---- 1. Prediction model ----------------------------------------------------
# Same terms as the reduced ANOVA, but arm angle is treated as NUMERIC so we
# can interpolate between 160 and 175 degrees. This assumes distance changes
# linearly in arm angle between the two tested levels -- we only tested the
# endpoints, so we do NOT extrapolate outside 160-175.
target_model <- lm(distance ~ hook_f * tension_f * stop_f +
                     arm_angle + stop_f:arm_angle, data = doe)
print(summary(target_model))

# ---- 2. Predictions at all 16 tested settings -------------------------------
grid <- expand.grid(hook_f    = levels(doe$hook_f),
                    tension_f = levels(doe$tension_f),
                    stop_f    = levels(doe$stop_f),
                    arm_angle = c(160, 175))
pred <- predict(target_model, newdata = grid, interval = "prediction",
                level = 0.95)
grid$predicted <- round(pred[, "fit"], 1)
grid$pi_lower  <- round(pred[, "lwr"], 1)
grid$pi_upper  <- round(pred[, "upr"], 1)
grid <- grid[order(grid$predicted), ]
print(grid, row.names = FALSE)
write.csv(grid, "output/targeting_table.csv", row.names = FALSE)

# ---- 3. Targeting solution --------------------------------------------------
# For each hook/tension/stop combination, solve for the arm angle that makes
# the predicted mean equal the target. Keep only solutions inside 160-175.
find_solutions <- function(target) {
  combos <- unique(grid[, c("hook_f", "tension_f", "stop_f")])
  out <- list()
  for (i in seq_len(nrow(combos))) {
    c160 <- cbind(combos[i, ], arm_angle = 160)
    c175 <- cbind(combos[i, ], arm_angle = 175)
    y160 <- predict(target_model, c160)
    y175 <- predict(target_model, c175)
    slope <- (y175 - y160) / 15                  # distance per degree
    if (abs(slope) < 1e-9) next
    arm <- 160 + (target - y160) / slope
    if (arm >= 160 && arm <= 175) {
      p <- predict(target_model, cbind(combos[i, ], arm_angle = arm),
                   interval = "prediction")
      out[[length(out) + 1]] <- data.frame(
        combos[i, ], arm_angle = round(arm, 1),
        predicted = round(p[, "fit"], 1),
        pi_lower = round(p[, "lwr"], 1), pi_upper = round(p[, "upr"], 1),
        pi_width = round(p[, "upr"] - p[, "lwr"], 1))
    }
  }
  if (length(out) == 0) return(NULL)
  sol <- do.call(rbind, out)
  sol[order(sol$pi_width), ]   # narrowest prediction interval first
}

plot_prediction <- function(target) {
  g <- grid[order(grid$predicted), ]
  n <- nrow(g)
  lab <- with(g, paste0("H", hook_f, " T", tension_f, " S", stop_f,
                        " A", arm_angle))
  op <- par(mar = c(4.5, 9, 3, 1))
  on.exit(par(op))
  plot(g$predicted, 1:n, xlim = range(g$pi_lower, g$pi_upper, target,
                                      na.rm = TRUE),
       pch = 16, yaxt = "n", ylab = "", xlab = "Predicted distance",
       main = "Predicted Distance with 95% Prediction Intervals")
  axis(2, at = 1:n, labels = lab, las = 1, cex.axis = 0.8)
  segments(g$pi_lower, 1:n, g$pi_upper, 1:n, col = "grey50", lwd = 2)
  if (!is.na(target)) abline(v = target, col = "red", lwd = 2, lty = 2)
}
save_png("targeting_prediction.png",
         function() plot_prediction(target_distance), width = 1300, height = 1000)

if (is.na(target_distance)) {
  message("target_distance is NA -- set it at the top of 04_targeting.R ",
          "to compute a targeting solution.")
} else {
  solutions <- find_solutions(target_distance)
  if (is.null(solutions)) {
    message("No setting reaches the target within 160-175 deg arm angle.")
  } else {
    print(solutions, row.names = FALSE)
    write.csv(solutions, "output/targeting_solutions.csv", row.names = FALSE)
    cat("Recommended setting (narrowest prediction interval):\n")
    print(solutions[1, ], row.names = FALSE)
  }
}

# ---- 4. Lesson 29 targeting results -----------------------------------------
# Enter your three shots in data/targeting_shots.csv with columns:
#   shot,hook,tension,stop_pin,arm_angle,distance
shots_path <- "data/targeting_shots.csv"
if (file.exists(shots_path) && !is.na(target_distance)) {
  shots <- read.csv(shots_path)
  shots <- shots[!is.na(shots$distance), ]
  if (nrow(shots) > 0) {
    shot_mean <- mean(shots$distance)
    cat(sprintf("Lesson 29: mean of %d shots = %.1f | target = %.1f | miss = %+.1f\n",
                nrow(shots), shot_mean, target_distance,
                shot_mean - target_distance))
    if (nrow(shots) >= 2) print(t.test(shots$distance, mu = target_distance))
    
    plot_results <- function() {
      plot(shots$shot, shots$distance, pch = 16, cex = 1.6,
           ylim = range(shots$distance, target_distance) + c(-10, 10),
           xlab = "Targeting shot", ylab = "Distance", xaxt = "n",
           main = "Lesson 29 Targeting Shots vs. Target")
      axis(1, at = shots$shot)
      abline(h = target_distance, col = "red", lwd = 2, lty = 2)
      abline(h = shot_mean, col = "steelblue", lwd = 2)
      legend("topright", c("Target", "Mean of shots"),
             col = c("red", "steelblue"), lty = c(2, 1), lwd = 2, bty = "n")
    }
    save_png("targeting_results.png", plot_results, width = 1100, height = 700)
  }
}