## Maximum between-group sum of squares over the k - 1 ordered splits of a
## SORTED vector. With centred data the between-group SS for a split after
## position j is S_j^2 * k / (j (k - j)), where S_j is the cumulative sum.
## Centring also avoids cancellation error (RIs ~1.52, differing in the
## 5th decimal place). Returns B0 and j* (size of the left group).
skm2_B0 <- function(xs) {
  k <- length(xs)
  S <- cumsum(xs - mean(xs))[-k]
  j <- seq_len(k - 1L)
  B <- S^2 * k / (j * (k - j))
  jstar <- which.max(B)            # first maximum, as in the C (strict >)
  list(B0 = B[jstar], split = jstar)
}

## lambda* = pi * B0 / (2 (pi - 2) sigma^2)
skm2_lambda <- function(xs, sigma = 4e-5) {
  b <- skm2_B0(xs)
  list(lambda = pi * b$B0 / (2 * (pi - 2) * sigma^2), split = b$split)
}
