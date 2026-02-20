## ------------------------------------------------------------------
## Optimised Normalization & Transformation (matrixStats version)
## ------------------------------------------------------------------

# Put this at the top of functions.R (if not already there)
library(matrixStats)

## ======================
##   NORMALIZATION
## ======================

normalization <- function(data, sequence, qualityControls, method) {
  # Work only on QC + Sample columns
  sample_inx <- sequence[, 1] %in% c("QC", "Sample")
  filteredData <- as.matrix(data[, sample_inx, drop = FALSE])
  
  rowNames <- rownames(filteredData)
  colNames <- colnames(filteredData)
  
  if (method == "QC (PQN)") {
    # qualityControls is already passed from server as data[, QC-cols]
    qcData <- as.matrix(qualityControls)
    
    # Safety: enforce same row order as filteredData (features)
    if (!is.null(rownames(qcData)) && !is.null(rownames(filteredData))) {
      qcData <- qcData[rownames(filteredData), , drop = FALSE]
    }
    
    # Reference profile = mean across QC samples per feature
    meanQC <- matrixStats::rowMeans2(qcData, na.rm = TRUE)
    
    # Ratio of each feature to reference
    ratio <- filteredData / meanQC
    
    # Median ratio per sample (column)
    med_ratios <- matrixStats::colMedians(ratio, na.rm = TRUE)
    
    # Divide each sample by its median ratio
    normalizedData <- sweep(filteredData, 2, med_ratios, `/`)
    
  } else if (method == "Median") {
    # Median normalization: each sample divided by its own median
    meds <- matrixStats::colMedians(filteredData, na.rm = TRUE)
    meds[meds == 0] <- NA_real_  # avoid division by 0
    
    normalizedData <- sweep(filteredData, 2, meds, `/`)
    
  } else if (method == "Sum") {
    # Sum normalization: scale to total = 1000
    sums <- matrixStats::colSums2(filteredData, na.rm = TRUE)
    sums[sums == 0] <- NA_real_
    
    # 1000 * x / sum for each column
    normalizedData <- 1000 * t(t(filteredData) / sums)
    
  } else if (method == "Sample amount") {
    # Sample amount normalization
    amount <- sequence[sample_inx, "amount"]
    amount <- as.numeric(amount)
    
    # Replace missing with median amount
    amount[is.na(amount)] <- stats::median(amount, na.rm = TRUE)
    amount[amount == 0] <- NA_real_  # avoid division by 0
    
    # Divide each sample (column) by its amount
    normalizedData <- sweep(filteredData, 2, amount, `/`)
    
  } else {
    stop("Unknown normalization method: ", method)
  }
  
  rownames(normalizedData) <- rowNames
  colnames(normalizedData) <- colNames
  
  return(normalizedData)
}

## ======================
##   TRANSFORMATION
## ======================

# Helper: clean infinite values if they occur after log/scaling
cleanData <- function(data) {
  if (sum(data == Inf, na.rm = TRUE) > 0) {
    inx <- data == Inf
    data[inx] <- NA
    data[inx] <- max(data, na.rm = TRUE) * 2
  }
  if (sum(data == -Inf, na.rm = TRUE) > 0) {
    inx <- data == -Inf
    data[inx] <- NA
    data[inx] <- min(data, na.rm = TRUE) / 2
  }
  data
}

# Log methods unchanged in spirit
selectLogMethod <- function(data, method) {
  switch(
    method,
    log2 = log2(data),
    log10 = log10(data),
    ln   = log(data),
    None = data
  )
}

# MatrixStats-based mean centering and autoscaling
meanCenter_mat <- function(data) {
  mu <- matrixStats::rowMeans2(data, na.rm = TRUE)
  sweep(data, 1, mu, `-`)
}

autoNorm_mat <- function(data) {
  mu <- matrixStats::rowMeans2(data, na.rm = TRUE)
  s  <- matrixStats::rowSds(data, na.rm = TRUE)
  s[s == 0 | is.na(s)] <- 1  # avoid division by 0
  
  centered <- sweep(data, 1, mu, `-`)
  sweep(centered, 1, s, `/`)
}

selectScalingMethod <- function(data, method) {
  switch(
    method,
    "Mean center" = meanCenter_mat(data),
    "Auto scale"  = autoNorm_mat(data),
    "None"        = data
  )
}

transformation <- function(data, sequence, logMethod, scaleMethod) {
  # Only QC + Sample columns are transformed
  sample_inx <- sequence[, 1] %in% c("QC", "Sample")
  filtered <- as.matrix(data[, sample_inx, drop = FALSE])
  
  # Optional: treat NA as 0 before log (same spirit as your old commented code)
  filtered[is.na(filtered)] <- 0
  
  # Log transform
  transformed <- selectLogMethod(filtered, logMethod)
  transformed <- cleanData(transformed)
  
  # Scaling
  scaled <- selectScalingMethod(transformed, scaleMethod)
  scaled <- cleanData(scaled)
  
  rownames(scaled) <- rownames(filtered)
  colnames(scaled) <- colnames(filtered)
  
  return(scaled)
}
