# ============================================================
# MATH38161 Coursework: PCA, Clustering and Reconstruction
# ============================================================

# ---------- 0. Output folders and automatic PNG saving ----------

output_dir <- file.path(getwd(), "MSML_project_outputs")
figure_dir <- file.path(output_dir, "figures")

dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

save_png <- function(filename, code, width = 1800, height = 1200, res = 200) {
  png(
    filename = file.path(figure_dir, filename),
    width = width,
    height = height,
    units = "px",
    res = res
  )

  on.exit(dev.off(), add = TRUE)
  eval(substitute(code), envir = parent.frame())
}


# ---------- 1. Read the data ----------

# The coursework uses digit_n.txt.
# This also accepts the duplicate filename digit_n(1).txt.
if (file.exists("digit_n.txt")) {
  data_file <- "digit_n.txt"
} else if (file.exists("digit_n(1).txt")) {
  data_file <- "digit_n(1).txt"
} else {
  stop("Cannot find digit_n.txt or digit_n(1).txt in the working directory.")
}

# Detect whether the first line contains column names such as V1, V2, ...
first_line <- readLines(data_file, n = 1, warn = FALSE)
has_header <- grepl("^\\s*\"?V1\"?\\s*,", first_line, ignore.case = TRUE)

rd_mat <- as.matrix(
  read.table(
    data_file,
    sep = ",",
    header = has_header,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
)

print(dim(rd_mat))

if (!identical(as.integer(dim(rd_mat)), c(3000L, 785L))) {
  stop("The data should have 3000 rows and 785 columns. Check the file format.")
}

label <- as.character(rd_mat[, 1])

image_mt <- as.matrix(rd_mat[, 2:785, drop = FALSE])
storage.mode(image_mt) <- "double"

if (any(!is.finite(image_mt))) {
  stop("The pixel data contain missing or non-numeric values.")
}

if (length(unique(label)) != 3L) {
  stop("The data should contain exactly three digit labels.")
}

# Example observations from the coursework
obs_d1 <- image_mt[100, ]
obs_d2 <- image_mt[1200, ]
obs_d3 <- image_mt[2200, ]


# ---------- Image plotting helper ----------


plot_digit <- function(x, title = "") {
  limits <- range(image_mt)
  x <- pmax(limits[1], pmin(limits[2], x))
  
  image(
    1:28,
    1:28,
    matrix(x, nrow = 28)[, 28:1],
    col = gray(seq(0, 1, length.out = 256)),
    axes = FALSE,
    xlab = "",
    ylab = "",
    main = title,
    asp = 1,
    zlim = limits
  )
}
save_png("00_Dataset_examples.png", {
  par(mfrow = c(1, 3), mar = c(1, 1, 3, 1))

  plot_digit(obs_d1, paste("Observation 100:", label[100]))
  plot_digit(obs_d2, paste("Observation 1200:", label[1200]))
  plot_digit(obs_d3, paste("Observation 2200:", label[2200]))

  par(mfrow = c(1, 1))
}, width = 1800, height = 700)


# ---------- 2. PCA and dimension reduction ----------

pca <- prcomp(image_mt, center = TRUE, scale. = FALSE)

# First 20 principal component scores
T20 <- pca$x[, 1:20, drop = FALSE]

digit <- factor(label)

if (nlevels(digit) != 3L) {
  stop("Expected three digit classes for plotting.")
}

cols <- setNames(
  c("steelblue", "tomato", "darkgreen"),
  levels(digit)
)

# Variance explained by the principal components
eigenvalues <- pca$sdev^2
variance_ratio <- eigenvalues / sum(eigenvalues)
cumulative_variance <- cumsum(variance_ratio)

pca_variance <- data.frame(
  Component = 1:20,
  Eigenvalue = eigenvalues[1:20],
  Variance_Proportion = variance_ratio[1:20],
  Cumulative_Variance = cumulative_variance[1:20]
)

print(pca_variance)

write.csv(
  pca_variance,
  file.path(output_dir, "PCA_variance_summary.csv"),
  row.names = FALSE
)

# PC1 versus PC2, coloured by digit label
save_png("01_PCA_projection.png", {
  plot(
    T20[, 1],
    T20[, 2],
    col = cols[as.character(digit)],
    pch = 19,
    cex = 0.5,
    xlab = "PC1",
    ylab = "PC2",
    main = "PCA Projection of Handwritten Digits"
  )

  legend(
    "topright",
    legend = levels(digit),
    col = cols,
    pch = 19
  )
})

# Scree plot for the first 20 principal components
save_png("02_PCA_scree_plot.png", {
  plot(
    1:20,
    eigenvalues[1:20],
    type = "b",
    pch = 19,
    xlab = "Principal Component",
    ylab = "Eigenvalue",
    main = "PCA Scree Plot"
  )
})

# Cumulative variance at selected component counts
variance_at_K <- data.frame(
  Components = c(2, 5, 10, 15, 20),
  Cumulative_Variance = cumulative_variance[c(2, 5, 10, 15, 20)]
)

print(variance_at_K)

write.csv(
  variance_at_K,
  file.path(output_dir, "PCA_cumulative_variance.csv"),
  row.names = FALSE
)


# ---------- 3. Clustering on the first 20 PCs ----------

set.seed(123)

n_clusters <- length(unique(label))

# K-means
km <- kmeans(
  T20,
  centers = n_clusters,
  nstart = 50
)

km_cluster <- km$cluster

print(table(KMeans_Cluster = km_cluster, Actual_Label = label))

# Hierarchical clustering using Euclidean distance
D <- dist(T20, method = "euclidean")

hc_single <- hclust(D, method = "single")
hc_complete <- hclust(D, method = "complete")
hc_average <- hclust(D, method = "average")
hc_ward <- hclust(D, method = "ward.D2")

cl_single <- cutree(hc_single, k = n_clusters)
cl_complete <- cutree(hc_complete, k = n_clusters)
cl_average <- cutree(hc_average, k = n_clusters)
cl_ward <- cutree(hc_ward, k = n_clusters)


# Match arbitrary cluster numbers to digit labels.
# With three clusters, all 3! label permutations are checked.
evaluate_cluster <- function(cluster, label) {
  digits <- sort(unique(label))

  if (length(digits) != 3L || length(unique(cluster)) != 3L) {
    stop("This evaluation function expects exactly three labels and clusters.")
  }

  permutations <- rbind(
    c(1, 2, 3),
    c(1, 3, 2),
    c(2, 1, 3),
    c(2, 3, 1),
    c(3, 1, 2),
    c(3, 2, 1)
  )

  errors <- numeric(nrow(permutations))

  for (i in seq_len(nrow(permutations))) {
    predicted <- digits[permutations[i, cluster]]
    errors[i] <- sum(predicted != label)
  }

  best <- which.min(errors)
  predicted <- digits[permutations[best, cluster]]

  list(
    predicted = predicted,
    misclassified = which(predicted != label),
    error_count = sum(predicted != label),
    error_rate = mean(predicted != label),
    accuracy = mean(predicted == label)
  )
}

clusters <- list(
  "K-means" = km_cluster,
  "Single" = cl_single,
  "Complete" = cl_complete,
  "Average" = cl_average,
  "Ward" = cl_ward
)

results <- lapply(
  clusters,
  evaluate_cluster,
  label = label
)

comparison <- data.frame(
  Method = names(results),
  Misclassified = sapply(results, function(x) x$error_count),
  Error_Rate = sapply(results, function(x) x$error_rate),
  Accuracy = sapply(results, function(x) x$accuracy)
)

comparison <- comparison[order(comparison$Error_Rate), ]

print(comparison)

write.csv(
  comparison,
  file.path(output_dir, "cluster_comparison.csv"),
  row.names = FALSE
)


# ---------- 4. Save hierarchical dendrograms ----------

save_png("03_Hierarchical_dendrograms.png", {
  par(mfrow = c(2, 2))

  plot(hc_single, labels = FALSE, hang = -1, main = "Single Linkage")
  rect.hclust(hc_single, k = n_clusters, border = 2:4)

  plot(hc_complete, labels = FALSE, hang = -1, main = "Complete Linkage")
  rect.hclust(hc_complete, k = n_clusters, border = 2:4)

  plot(hc_average, labels = FALSE, hang = -1, main = "Average Linkage")
  rect.hclust(hc_average, k = n_clusters, border = 2:4)

  plot(hc_ward, labels = FALSE, hang = -1, main = "Ward's Method")
  rect.hclust(hc_ward, k = n_clusters, border = 2:4)

  par(mfrow = c(1, 1))
}, width = 2200, height = 1600)


# ---------- 5. Plot the best method and its misclassifications ----------

best_method <- comparison$Method[1]
best_result <- results[[best_method]]

predicted <- best_result$predicted
wrong <- best_result$misclassified

save_png("04_Best_method_and_misclassifications.png", {
  par(mfrow = c(1, 2))

  plot(
    T20[, 1],
    T20[, 2],
    col = cols[predicted],
    pch = 19,
    cex = 0.5,
    xlab = "PC1",
    ylab = "PC2",
    main = paste("Clustering:", best_method)
  )

  legend(
    "topright",
    legend = levels(digit),
    col = cols,
    pch = 19
  )

  plot(
    T20[, 1],
    T20[, 2],
    col = "grey80",
    pch = 19,
    cex = 0.5,
    xlab = "PC1",
    ylab = "PC2",
    main = "Misclassified Observations"
  )

  points(
    T20[wrong, 1],
    T20[wrong, 2],
    col = "red",
    pch = 19,
    cex = 0.7
  )

  legend(
    "topright",
    legend = c("Other observations", "Misclassified"),
    col = c("grey80", "red"),
    pch = 19
  )

  par(mfrow = c(1, 1))
}, width = 2400, height = 1200)

confusion_best <- table(
  Actual = label,
  Predicted = predicted
)

print(confusion_best)

write.csv(
  as.data.frame.matrix(confusion_best),
  file.path(output_dir, "best_method_confusion_matrix.csv"),
  row.names = TRUE
)


# ---------- 6. PCA reconstruction ----------

# For centred data X_c, T = X_c U.
# Since U is orthogonal, X_c = T U^T.
# The mean is added back to recover the original data scale.

reconstruct <- function(K) {
  TK <- pca$x[, 1:K, drop = FALSE]
  UK <- pca$rotation[, 1:K, drop = FALSE]

  X_hat_centered <- TK %*% t(UK)
  X_hat <- sweep(X_hat_centered, 2, pca$center, "+")

  X_hat
}

K_values <- c(2, 5, 10, 15)

X_hat_2 <- reconstruct(2)
X_hat_5 <- reconstruct(5)
X_hat_10 <- reconstruct(10)
X_hat_15 <- reconstruct(15)

# Save the reduced-memory representation for each K:
# scores, loadings, and the mean needed to reconstruct X_hat.
for (K in K_values) {
  compressed <- list(
    scores = pca$x[, 1:K, drop = FALSE],
    loadings = pca$rotation[, 1:K, drop = FALSE],
    mean = pca$center
  )

  saveRDS(
    compressed,
    file = file.path(output_dir, paste0("compressed_PC", K, ".rds"))
  )
}


# ---------- 7. Random image from each digit and reconstructions ----------

set.seed(123)

digits <- sort(unique(label))

selected <- sapply(digits, function(d) {
  sample(which(label == d), 1)
})

print(selected)

save_png("05_PCA_reconstruction_examples.png", {
  par(
    mfrow = c(3, 5),
    mar = c(1, 1, 2, 1)
  )

  for (i in selected) {
    plot_digit(image_mt[i, ], paste("Original:", label[i]))
    plot_digit(X_hat_2[i, ], "2 PCs")
    plot_digit(X_hat_5[i, ], "5 PCs")
    plot_digit(X_hat_10[i, ], "10 PCs")
    plot_digit(X_hat_15[i, ], "15 PCs")
  }

  par(mfrow = c(1, 1))
}, width = 2200, height = 1400)


# ---------- 8. Reconstruction error and explained variance ----------

MSE <- sapply(K_values, function(K) {
  mean((image_mt - reconstruct(K))^2)
})

reconstruction_results <- data.frame(
  Components = K_values,
  MSE = MSE,
  RMSE = sqrt(MSE),
  Explained_Variance = cumulative_variance[K_values]
)

print(reconstruction_results)

write.csv(
  reconstruction_results,
  file.path(output_dir, "reconstruction_results.csv"),
  row.names = FALSE
)

save_png("06_PCA_reconstruction_error.png", {
  plot(
    K_values,
    MSE,
    type = "b",
    pch = 19,
    col = "steelblue",
    xlab = "Number of Principal Components",
    ylab = "Mean Squared Error",
    main = "PCA Reconstruction Error"
  )
})


# ---------- 9. Compression summary ----------

n <- nrow(image_mt)
d <- ncol(image_mt)

# Counts stored numeric values, not file bytes:
# original pixels versus scores + loadings + mean.
original_size <- n * d

compressed_size <- n * K_values +
  d * K_values +
  d

compression <- data.frame(
  Components = K_values,
  Original_Values = original_size,
  Compressed_Values = compressed_size,
  Reduction_Percentage = 100 * (1 - compressed_size / original_size)
)

print(compression)

write.csv(
  compression,
  file.path(output_dir, "compression_results.csv"),
  row.names = FALSE
)

cat(
  "\nAll generated figures, tables, and compressed PCA files are saved in:\n",
  normalizePath(output_dir, mustWork = FALSE),
  "\n"
)

# Examine digit 8 observations assigned to digit 6
wrong_8_to_6 <- which(label == "8" & predicted == "6")

save_png("07_Misclassified_8_to_6.png", {
  par(mfrow = c(4, 4), mar = c(1, 1, 2, 1))
  
  for (i in wrong_8_to_6) {
    plot_digit(image_mt[i, ], paste("Obs:", i))
  }
  
  par(mfrow = c(1, 1))
}, width = 1800, height = 1600)
