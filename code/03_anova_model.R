# =============================================================================
# 03_anova_model.R  --  Screening ANOVA, effect estimates, model adequacy
# Requires: 01_load_clean.R (data frame `doe`)
# Output:   output/full_anova.txt, output/reduced_anova.txt,
#           output/effect_estimates.csv
#           figures/pareto_effects.png, figures/residual_diagnostics.png,
#           figures/residuals_run_order.png
# =============================================================================

if (!exists("doe")) source("code/01_load_clean.R")
if (!exists("save_png")) source("code/02_eda.R")
dir.create("output", showWarnings = FALSE)

alpha <- 0.05   # standard significance level for a screening experiment

# ---- 1. Full 2^4 factorial model --------------------------------------------
# All 4 main effects + 6 two-way + 4 three-way + 1 four-way = 15 terms.
# With 2 replicates: error df = 32 - 1 (intercept) - 15 = 16 (pure error).
full_model <- aov(distance ~ hook_f * tension_f * stop_f * arm_f, data = doe)
full_summary <- summary(full_model)
print(full_summary)
capture.output(full_summary, file = "output/full_anova.txt")

# ---- 2. Effect estimates ----------------------------------------------------
# For a 2-level factor coded -1/+1:
#   effect = mean(y at +1) - mean(y at -1) = 2 * (lm coefficient)
coded_model <- lm(distance ~ A_hook * B_tension * C_stop * D_arm, data = doe)
coefs   <- coef(coded_model)[-1]            # drop intercept
effects <- data.frame(
  term    = names(coefs),
  effect  = round(2 * coefs, 2),
  p_value = signif(summary(coded_model)$coefficients[-1, "Pr(>|t|)"], 3),
  row.names = NULL
)
effects$significant <- effects$p_value <= alpha
effects <- effects[order(-abs(effects$effect)), ]
print(effects, row.names = FALSE)
write.csv(effects, "output/effect_estimates.csv", row.names = FALSE)

# Quick check that the -1/+1 effect formula matches the lm coefficient
stopifnot(isTRUE(all.equal(
  mean(doe$distance[doe$B_tension ==  1]) -
    mean(doe$distance[doe$B_tension == -1]),
  unname(2 * coef(coded_model)["B_tension"]))))

# Pareto chart of absolute effects (red = significant at alpha)
plot_pareto <- function() {
  e <- effects[order(abs(effects$effect)), ]
  op <- par(mar = c(4.5, 16, 3, 1))
  on.exit(par(op))
  barplot(abs(e$effect), names.arg = e$term, horiz = TRUE, las = 1,
          col = ifelse(e$significant, "firebrick", "grey70"),
          xlab = "|Effect| on distance",
          main = paste0("Pareto Chart of Effects (red = p <= ", alpha, ")"))
}
save_png("pareto_effects.png", plot_pareto, width = 1400, height = 1000)

# ---- 3. Reduced model -------------------------------------------------------
# Significant at alpha = 0.05: tension, stop, arm, hook:tension, hook:stop,
# stop:arm, hook:tension:stop.
# Hierarchy: hook:tension:stop requires hook, tension, stop and all their
# two-way interactions, so hook (p = 0.59) and tension:stop (p = 0.11) stay.
# stop:arm requires stop and arm.
#   hook_f * tension_f * stop_f  -> hook, tension, stop, hook:tension,
#                                   hook:stop, tension:stop, hook:tension:stop
#   + arm_f + stop_f:arm_f       -> arm, stop:arm
# 9 terms -> error df = 32 - 1 - 9 = 22
reduced_model <- aov(distance ~ hook_f * tension_f * stop_f +
                       arm_f + stop_f:arm_f, data = doe)
reduced_summary <- summary(reduced_model)
print(reduced_summary)
capture.output(reduced_summary, file = "output/reduced_anova.txt")

# Did dropping the 6 terms lose significant explanatory power?
# (Partial F-test: H0 = the dropped terms are all zero)
model_compare <- anova(reduced_model, full_model)
print(model_compare)
capture.output(model_compare, file = "output/reduced_vs_full.txt", append = FALSE)

r2 <- summary.lm(reduced_model)$r.squared
adj_r2 <- summary.lm(reduced_model)$adj.r.squared
cat(sprintf("Reduced model: R^2 = %.3f, adjusted R^2 = %.3f, residual SE = %.2f\n",
            r2, adj_r2, summary.lm(reduced_model)$sigma))

# ---- 4. Model adequacy (residual diagnostics) -------------------------------
res <- residuals(reduced_model)
fit <- fitted(reduced_model)

plot_diagnostics <- function() {
  op <- par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1))
  on.exit(par(op))
  qqnorm(res, main = "Normal Q-Q of Residuals", pch = 16)
  qqline(res, col = "red", lwd = 2)
  plot(fit, res, pch = 16, xlab = "Fitted distance", ylab = "Residual",
       main = "Residuals vs. Fitted")
  abline(h = 0, col = "red", lty = 2)
  hist(res, breaks = 8, col = "grey80", main = "Histogram of Residuals",
       xlab = "Residual")
  plot(doe$run_order, res, pch = 16, xlab = "Run order", ylab = "Residual",
       main = "Residuals vs. Run Order (independence)")
  abline(h = 0, col = "red", lty = 2)
}
save_png("residual_diagnostics.png", plot_diagnostics, width = 1300, height = 1000)

# Normality: H0 = residuals are normal
shapiro_result <- shapiro.test(res)
print(shapiro_result)

# Constant variance across the 16 treatment combinations: H0 = equal variances
# (Note: only 2 obs per cell, so this test has low power -- lean on the plot.)
bartlett_result <- bartlett.test(distance ~ interaction(hook_f, tension_f,
                                                        stop_f, arm_f),
                                 data = doe)
print(bartlett_result)

capture.output(shapiro_result, bartlett_result,
               file = "output/assumption_tests.txt")
cat("ANOVA outputs saved to output/, figures to figures/\n")