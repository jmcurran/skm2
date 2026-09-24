test_that("B0 matches the textbook between-group sum of squares", {
  xs = withr::with_seed(2, sort(rnorm(9)))
  bgss = vapply(1:8, function(j) {
    m = mean(xs)
    m1 = mean(xs[1:j])
    m2 = mean(xs[-(1:j)])
    j * (m1 - m)^2 + (9 - j) * (m2 - m)^2
  }, numeric(1))
  b = skm2B0(xs)
  expect_equal(b$b0, max(bgss))
  expect_equal(b$split, which.max(bgss))
})

test_that("lambda is scaled by sigma squared", {
  xs = c(0, 0, 1, 1)
  expect_equal(
    skm2Lambda(xs, sigma = 2)$lambda,
    skm2Lambda(xs, sigma = 1)$lambda / 4
  )
})
