test_that("well separated groups are found, labelled by increasing RI", {
  s <- 4e-5
  x <- c(1.5200 + (0:4) * 0.1 * s, 1.5180 + (0:4) * 0.1 * s)
  res <- skm2(x, table = balpha_1997)
  expect_equal(res$n_groups, 2L)
  expect_equal(res$groups, rep(c(2L, 1L), each = 5))
})

test_that("identical values form one group", {
  res <- skm2(rep(1.518, 8), table = balpha_1997)
  expect_equal(res$n_groups, 1L)
  expect_true(all(res$groups == 1L))
})

test_that("edge cases", {
  expect_equal(skm2(1.518, table = balpha_1997)$groups, 1L)
  expect_equal(skm2(numeric(0), table = balpha_1997)$n_groups, 0L)
  expect_error(skm2(c(1.518, NA), table = balpha_1997))
})

test_that("B0 matches the textbook between-group sum of squares", {
  set.seed(2)
  xs <- sort(rnorm(9))
  bgss <- sapply(1:8, function(j) {
    m <- mean(xs); m1 <- mean(xs[1:j]); m2 <- mean(xs[-(1:j)])
    j * (m1 - m)^2 + (9 - j) * (m2 - m)^2
  })
  b <- skm2:::skm2_B0(xs)
  expect_equal(b$B0, max(bgss))
  expect_equal(b$split, which.max(bgss))
})

test_that("k = 2 critical values are exact and close to the old table", {
  tab <- skm2_make_table(k = 2, nsim = 100)
  expect_equal(unname(tab[1, ]),
               pi / (2 * (pi - 2)) * qchisq(1 - c(0.1, 0.05, 0.01), 1))
  expect_equal(unname(tab[1, ]), unname(balpha_1997[1, ]),
               tolerance = 0.03)
})

test_that("simulated table is close to the original", {
  tab <- skm2_make_table(k = c(5, 10), nsim = 20000, seed = 1)
  ## as.vector() drops the lower/upper/nsim/seed attributes as well as names
  expect_equal(as.vector(tab), as.vector(balpha_1997[c("5", "10"), ]),
               tolerance = 0.05)
})

test_that("a supplied table is used", {
  x <- c(1.5180, 1.5181)
  big <- matrix(1e6, 1, 1, dimnames = list("2", "0.01"))
  expect_equal(skm2(x, table = big)$n_groups, 1L)
  tiny <- matrix(0, 1, 1, dimnames = list("2", "0.01"))
  expect_equal(skm2(x, table = tiny)$n_groups, 2L)
})

test_that("skm2_table() returns a usable table without prompting", {
  tab <- suppressWarnings(skm2_table(ask = FALSE))
  expect_true(is.matrix(tab))
  expect_true(all(c("0.1", "0.05", "0.01") %in% colnames(tab)))
  expect_false(is.null(attr(tab, "source")))
})

test_that("balpha_1997 data set is the original table", {
  expect_equal(dim(balpha_1997), c(98L, 3L))
  expect_equal(unname(balpha_1997["10", "0.05"]), 17.537937)
})

test_that("skm2_cores() respects the option and returns a positive integer", {
  expect_true(skm2_cores() >= 1L)
  withr_opt <- options(skm2.cores = 3); on.exit(options(withr_opt))
  expect_equal(skm2_cores(), 3L)
})

test_that("tables are reproducible and do not disturb the caller's RNG", {
  set.seed(42); before <- runif(1)
  set.seed(42)
  a <- skm2_make_table(k = 3:4, nsim = 2000, seed = 7, cores = 1)
  after <- runif(1)
  expect_equal(before, after)
  b <- skm2_make_table(k = 3:4, nsim = 2000, seed = 7, cores = 1)
  expect_equal(a, b)
})
