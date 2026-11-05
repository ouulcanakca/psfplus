test_that("the C k-means gives the same result as stats::kmeans from the same starting centers", {
  sets <- list(as.matrix(iris[, 1:4]), as.matrix(faithful),
               t(matrix(as.numeric(nottem), nrow = 12)), t(matrix(as.numeric(AirPassengers), nrow = 12)))
  for (x in sets) {
    cn <- unique(x)
    for (k in 2:5) {
      idx <- round(seq(1, nrow(cn), length.out = k))
      r <- stats::kmeans(x, cn[idx, , drop = FALSE], iter.max = 50)
      z <- .Call(C_psf_kmeans_hw, x, cn, matrix(as.integer(idx), nrow = k), 50L, 1L)
      expect_equal(z$cluster, unname(r$cluster))
      expect_equal(z$centers, unname(r$centers))
      expect_equal(z$withinss, r$withinss)
      expect_equal(z$iters, r$iter)
    }
  }
})

test_that("the start with the smallest within-cluster sum of squares is kept", {
  x <- as.matrix(faithful)
  cn <- unique(x)
  idx <- matrix(c(1L, 2L, 5L, 100L, 200L, 250L, 30L, 31L), nrow = 2)
  z <- .Call(C_psf_kmeans_hw, x, cn, idx, 50L, 1L)
  tot <- apply(idx, 2, function (i) sum(stats::kmeans(x, cn[i, ], iter.max = 50)$withinss))
  expect_equal(z$best, which.min(tot))
})

test_that("the result does not depend on the number of threads", {
  x <- t(matrix(as.numeric(nottem), nrow = 12))
  cn <- unique(x)
  idx <- vapply(1:10, function (s) as.integer(c(s, s + 5, s + 10)), integer(3))
  expect_identical(.Call(C_psf_kmeans_hw, x, cn, idx, 50L, 1L),
                   .Call(C_psf_kmeans_hw, x, cn, idx, 50L, 4L))
})

test_that("k-means with one cluster or as many clusters as rows uses stats::kmeans as before", {
  x <- matrix(c(1, 2, 3, 10, 11, 12), ncol = 2)
  expect_equal(run_kmeans(x, 1, 1)$cluster, c(1L, 1L, 1L))
  expect_error(run_kmeans(x, 3, 1), "between 1 and nrow")
})

test_that("psf gives the same model with the C k-means and with stats::kmeans", {
  p_c <- psf(nottem)
  old <- options(psfplus.use_c = FALSE)
  p_r <- psf(nottem)
  options(old)
  expect_equal(c(p_c$k, p_c$w), c(p_r$k, p_r$w))
  expect_equal(predict(p_c, n.ahead = 12), predict(p_r, n.ahead = 12))
})
