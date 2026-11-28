# SE375 DOE Project: Statapult Screening Experiment

**Section G1** · CDT First Last '28 · CDT First Last '28 · CDT First Last '28

📹 **Presentation video:** [link TBD](#)

## 1. Problem
Identify which Statapult factors significantly affect launch distance, find any notable interactions, and use the results to hit an assigned target of **___**.

## 2. Experimental design
Replicated 2⁴ full factorial: 16 treatment combinations × 2 replicates = 32 shots, in randomized run order.

| Factor | Low (−1) | High (+1) |
|---|---|---|
| A: Hook Position | #1 | #3 |
| B: Tension Pin | #1 | #3 |
| C: Stop Angle Pin | #3 | #5 |
| D: Arm Angle | 160° | 175° |

**Fixed:** Projectile = Smooth; ___ (other fixed settings)

## 3. Data collection
What happened on Lesson 28, and any complications.

## 4. Analysis
### 4.1 Exploratory plots
<!-- ![Main effects](figures/main_effects.png) -->

### 4.2 ANOVA
### 4.3 Model adequacy
### 4.4 Targeting solution

## 5. Lesson 29 targeting results

## 6. Conclusions and recommendations

## Reproducing this analysis
From the repo root in R or RStudio:
```r
source("code/00_run_all.R")
```
Base R only, no packages required.

## Repository structure
```
code/      R scripts (run 00_run_all.R)
data/      raw and cleaned experiment data
figures/   every figure shown in this README
output/    model summaries and tables
```
