# Crossunder function, base R only
crossunder <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) stop("Both arrays should have the same length")

  # Initialize a vector to store the crossunder signals, first point is "None"
  crossunder_signals <- rep("None", length(arr1))

  # Check for crossunder signals at each data point, starting at the second point
  for (i in seq_len(length(arr1))[-1]) {
    if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossunder_signals[i] <- "True"
    } else {
      crossunder_signals[i] <- "False"
    }
  }

  return(crossunder_signals)
}
