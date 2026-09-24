test_that("k = 2 critical values are exact and close to the old table", {
  tab = skm2MakeTable(k = 2, nsim = 100, progress = FALSE)
  expect_equal(
    unname(tab[1, ]),
    pi / (2 * (pi - 2)) * qchisq(1 - c(0.1, 0.05, 0.01), 1)
  )
  expect_equal(unname(tab[1, ]), unname(balpha1997[1, ]), tolerance = 0.03)
})

test_that("simulated table is close to the original", {
  tab = skm2MakeTable(k = c(5, 10), nsim = 20000, seed = 1, progress = FALSE)
  ## as.vector() drops the lower/upper/nsim/seed attributes as well as names
  expect_equal(
    as.vector(tab),
    as.vector(balpha1997[c("5", "10"), ]),
    tolerance = 0.05
  )
})

test_that("tables are reproducible and do not disturb the caller's RNG", {
  before = withr::with_seed(42, runif(1))
  after = withr::with_seed(42, {
    skm2MakeTable(k = 3:4, nsim = 2000, seed = 7, cores = 1, progress = FALSE)
    runif(1)
  })
  expect_equal(before, after)

  a = skm2MakeTable(k = 3:4, nsim = 2000, seed = 7, cores = 1, progress = FALSE)
  b = skm2MakeTable(k = 3:4, nsim = 2000, seed = 7, cores = 1, progress = FALSE)
  expect_equal(a, b)
})

test_that("skm2Cores() respects the option and returns a positive integer", {
  expect_true(skm2Cores() >= 1L)
  withr::local_options(skm2.cores = 3)
  expect_equal(skm2Cores(), 3L)
})
