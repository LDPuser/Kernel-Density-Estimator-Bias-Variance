# Bias-Variance Tradeoff in Kernel Density Estimation

An interactive Shiny application to visualize and understand the bias-variance tradeoff in kernel density estimation.

![Main Visualization](assets/main_viz.png)

## Goal

This app demonstrates how the bandwidth parameter (h) affects the quality of kernel density estimates through the lens of the bias-variance tradeoff. By adjusting h and running simulations, users can observe:

- How **small bandwidths** lead to low bias but high variance (overfitting)
- How **large bandwidths** lead to high bias but low variance (underfitting)  
- How to find the **optimal bandwidth** that minimizes total error (MSE = Bias² + Variance)

![Bias-Variance Tradeoff](assets/trade-off.png)

## Requirements

- R (≥ 4.0)
- R packages: `shiny`, `ggplot2`, `gridExtra`, `bslib`

Install required packages:
```r
install.packages(c("shiny", "ggplot2", "gridExtra", "bslib"))
```

## Usage

### Option 1: Run locally

1. Clone or download this repository
2. Open R/RStudio in the project directory
3. Run:
```r
shiny::runApp()
```

### Option 2: Run directly from GitHub

```r
shiny::runGitHub("Kernel-Density-Estimator-Bias-Variance", username = "LDPuser", subdir = "shiny")
```

## How to Use the App

1. **Adjust bandwidth (h)**: Use the slider to change the smoothing parameter
2. **Set sample size**: Choose how many data points to generate
3. **Set number of simulations**: Control how many samples to run for variance assessment
4. **Select distribution**: Choose between Normal, Gaussian Mixture, or Uniform
5. **Run simulation**: Click the button to generate new samples

The app displays:
- **Main Visualization**: Shows true density (red), individual estimates, mean estimate (dashed blue), and variance envelope (gray)
- **Bias-Variance Tradeoff**: Plots how Bias², Variance, and MSE evolve with bandwidth
- **Theory**: Some background on the mathematical concepts

## Key Insight

Compare the dashed blue line (mean estimate) to the red line (truth) to assess **bias**. Observe the width of the gray area to assess **variance**.