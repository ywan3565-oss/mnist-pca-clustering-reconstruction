# mnist-pca-clustering-reconstruction
PCA, K-means and hierarchical clustering, and image reconstruction on a 3,000-sample MNIST subset in R.
# PCA, Clustering, and Reconstruction on Handwritten Digits (MNIST Subset)

An exploratory data analysis and dimension-reduction study in **R** on a 3,000-sample subset of MNIST handwritten digits (28×28 grayscale images across three digit classes, 1,000 samples per class).

## Overview

This project investigates how principal component analysis (PCA) supports dimension reduction, unsupervised clustering, and lossy image compression on high-dimensional image data:

1. **Dimensionality Reduction (784 → 20 PCs)**: Centred PCA via `prcomp()` without scaling, examining PC1–PC2 projections, scree plot decay, and cumulative explained variance.
2. **Clustering & Error Analysis (`k = 3`)**: Compares **K-means** (`nstart = 50`) and four hierarchical clustering linkages (**Single**, **Complete**, **Average**, **Ward** via `ward.D2`) on the first 20 PC scores using optimal label permutation matching.
3. **Reconstruction & Storage Trade-off**: Evaluates reduced-order reconstructions ($\hat{X}_K = T_K U_K^T + \mathbf{1}_n \mu^T$) for $K \in \{2, 5, 10, 15\}$, comparing stored value counts against MSE/RMSE and visual fidelity.

## Key Results

- **Variance Retained**: The first 20 principal components capture **66.74%** of total variance while reducing feature dimensionality by **97.45%** (784 to 20).
- **Clustering Performance**: **Ward's method** achieves the lowest misclassification rate (**1.37%**, 41/3,000 errors; **98.63%** accuracy), outperforming **K-means** (**5.23%** error, 157/3,000 errors) and linkage methods affected by chaining or imbalanced cluster sizes.
- **Compression vs. Reconstruction**: Retaining 15 PCs reduces stored numerical entries by **97.55%** (from 2,352,000 to 57,544) and lowers MSE from **3237.22** ($K=2$) to **1639.97** ($K=15$).

## Repository Structure

- `R/analysis.R` — End-to-end R script for data loading, PCA, clustering evaluation, image reconstruction, and compression summary.
- `figures/` — Generated visualisations (PCA projection, scree plot, dendrograms, misclassification plots, and reconstruction grids).

## How to Run

1. Place `digit_n.txt` (3000 rows × 785 columns: label + 784 pixel intensities) in the working directory.
2. Run the script in R:
   ```r
   source("MSML_project.R")
