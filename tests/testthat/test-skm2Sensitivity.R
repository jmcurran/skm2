## skm2() and skm2Sensitivity() should agree at every sigma, including the
## step boundaries themselves.
expectAgreement = function(x, alphas = c(0.1, 0.05, 0.01), nsim = 10000) {
  sens = skm2Sensitivity(x, alpha = alphas, nsim = nsim, table = balpha1997)
  for (a in alphas) {
    st = sens$steps[sens$steps$alpha == a, ]
    edges = c(st$sigmaLower[-1], st$sigmaUpper[-nrow(st)])
    grid = c(edges, 10^seq(-7, -3, length.out = 40))
    for (s in grid) {
      res = skm2(x, sigma = s, alpha = a, nsim = nsim, table = balpha1997)
      expect_identical(skm2GroupsAt(sens, s, alpha = a), res$groups)
      expect_identical(
        st$nGroups[findInterval(s, st$sigmaLower)], res$nGroups
      )
    }
  }
  invisible(sens)
}

test_that("skm2Sensitivity agrees with skm2 on simulated data", {
  set.seed(2026)
  s = 4e-5
  x = c(
    rnorm(8, 1.5180, s), rnorm(6, 1.5180 + 4 * s, s),
    rnorm(5, 1.5190, s)
  )
  expectAgreement(x)
  expectAgreement(round(x, 5))
})

test_that("skm2Sensitivity agrees with skm2 on caseRI.csv", {
  path = system.file("extdata", "caseRI.csv", package = "skm2")
  expectAgreement(utils::read.csv(path)$ri)
})

test_that("the number of groups falls from the distinct values to one", {
  set.seed(1)
  x = round(rnorm(30, 1.518, 1e-4), 5)
  sens = skm2Sensitivity(x, alpha = c(0.1, 0.05, 0.01), table = balpha1997)
  for (a in sens$alpha) {
    st = sens$steps[sens$steps$alpha == a, ]
    expect_true(all(diff(st$nGroups) < 0))
    expect_equal(st$nGroups[1], length(unique(x)))
    expect_equal(st$nGroups[nrow(st)], 1L)
    expect_equal(st$sigmaLower[1], 0)
    expect_equal(st$sigmaUpper[nrow(st)], Inf)
    expect_equal(st$sigmaLower[-1], st$sigmaUpper[-nrow(st)])
  }
})

test_that("the nodes hold the full tree and its thresholds", {
  x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
  sens = skm2Sensitivity(x, alpha = 0.05, table = balpha1997)
  nodes = sens$nodes
  expect_equal(nrow(nodes), length(x) - 1L)
  expect_equal(nodes$k[1], 6L)
  expect_equal(nodes$splitAfter[1], 3L)
  expect_true(is.na(nodes$parent[1]))
  expect_equal(
    nodes$lambdaCrit, unname(balpha1997[as.character(nodes$k), "0.05"])
  )
  expect_equal(
    nodes$sigmaCrit,
    sqrt(pi * nodes$B0 / (2 * (pi - 2) * nodes$lambdaCrit))
  )
  expect_true(all(nodes$sigmaEff <= nodes$sigmaCrit))
  child = !is.na(nodes$parent)
  expect_true(all(nodes$sigmaEff[child] <= nodes$sigmaEff[nodes$parent[child]]))
})

test_that("tied values are never split", {
  x = c(rep(1.5180, 4), rep(1.5185, 3))
  sens = skm2Sensitivity(x, alpha = 0.05, table = balpha1997)
  tied = sens$nodes$B0 == 0
  expect_true(any(tied))
  expect_true(all(sens$nodes$sigmaCrit[tied] == 0))
  expect_equal(sens$steps$nGroups, c(2L, 1L))
  expect_identical(
    skm2GroupsAt(sens, 1e-9), skm2(x, 1e-9, 0.05, table = balpha1997)$groups
  )

  same = skm2Sensitivity(rep(1.518, 5), table = balpha1997)
  expect_equal(same$steps$nGroups, 1L)
  expect_identical(skm2GroupsAt(same, 1e-9), rep(1L, 5))
})

test_that("one fragment and none give one row of steps", {
  one = skm2Sensitivity(1.518, table = balpha1997)
  expect_equal(nrow(one$nodes), 0L)
  expect_equal(one$steps$nGroups, 1L)
  expect_identical(skm2GroupsAt(one, 4e-5), 1L)

  none = skm2Sensitivity(numeric(0), table = balpha1997)
  expect_equal(none$steps$nGroups, 0L)
  expect_identical(skm2GroupsAt(none, 4e-5), integer(0))
})

test_that("critical values beyond the table are simulated", {
  set.seed(3)
  x = c(rnorm(55, 1.5180, 4e-5), rnorm(50, 1.5184, 4e-5))
  expect_message(
    sens <- skm2Sensitivity(x, alpha = 0.05, nsim = 200, table = balpha1997),
    "Simulating"
  )
  expect_equal(max(sens$nodes$k), 105L)
  for (s in c(2e-5, 4e-5, 8e-5)) {
    expect_identical(
      skm2GroupsAt(sens, s),
      skm2(x, s, 0.05, nsim = 200, table = balpha1997)$groups
    )
  }
})

test_that("an skm2 object supplies the data and level", {
  x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
  res = skm2(x, alpha = 0.05, table = balpha1997)
  sens = skm2Sensitivity(res, table = balpha1997)
  expect_equal(sens$alpha, 0.05)
  expect_equal(sens$x, x)
  expect_identical(skm2GroupsAt(sens, 4e-5), res$groups)

  both = skm2Sensitivity(res, alpha = c(0.1, 0.01), table = balpha1997)
  expect_equal(both$alpha, c(0.1, 0.01))
})

test_that("skm2GroupsAt needs a level when there are several", {
  x = c(1.51800, 1.51801, 1.51830, 1.51832)
  sens = skm2Sensitivity(x, alpha = c(0.05, 0.01), table = balpha1997)
  expect_error(skm2GroupsAt(sens, 4e-5), "several levels")
  expect_error(skm2GroupsAt(sens, 4e-5, alpha = 0.1), "must be one of")
  expect_length(skm2GroupsAt(sens, 4e-5, alpha = 0.01), 4)
})

test_that("sigmaThreshold matches the test of lambda* exactly", {
  set.seed(4)
  for (i in 1:200) {
    b0 = runif(1, 1e-11, 1e-7)
    crit = runif(1, 2, 20)
    s = sigmaThreshold(b0, crit)
    expect_false(lambdaFromB0(b0, s) > crit)
    expect_true(lambdaFromB0(b0, nextDouble(s, up = FALSE)) > crit)
  }
})

test_that("nextDouble steps by one unit in the last place", {
  for (s in c(1, 2, 0.75, 3e-5, 2^-20)) {
    up = nextDouble(s, up = TRUE)
    down = nextDouble(s, up = FALSE)
    expect_true(up > s && down < s)
    expect_equal(nextDouble(up, up = FALSE), s)
    expect_equal(nextDouble(down, up = TRUE), s)
  }
})

test_that("print and plot work", {
  x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
  sens = skm2Sensitivity(x, alpha = c(0.05, 0.01), table = balpha1997)
  out = capture.output(print(sens))
  expect_match(out[1], "6 fragments")
  expect_true(any(grepl("alpha = 0.01", out)))
  expect_true(any(grepl("Inf", out)))

  pdf(NULL)
  on.exit(dev.off())
  expect_invisible(plot(sens))
  expect_invisible(plot(sens, logX = TRUE, sigma = NULL))
})

test_that("print shows a window of intervals around sigma", {
  path = system.file("extdata", "caseRI.csv", package = "skm2")
  sens = skm2Sensitivity(utils::read.csv(path)$ri, alpha = 0.05)
  out = capture.output(print(sens, n = 5))
  expect_true(any(grepl("smaller sigma", out)))
  expect_true(any(grepl("larger sigma", out)))
  marked = grep("<- sigma", out, value = TRUE)
  expect_length(marked, 1)
  expect_match(marked, " 15 ")
  all = capture.output(print(sens, n = Inf))
  expect_false(any(grepl("interval", all)))
  expect_length(all, 3 + nrow(sens$steps) + 1)
})

test_that("windowRows stays inside the table", {
  expect_equal(windowRows(5, 3, 10), 1:5)
  expect_equal(windowRows(20, 1, 5), 1:5)
  expect_equal(windowRows(20, 20, 5), 16:20)
  expect_equal(windowRows(20, 10, 5), 8:12)
})
