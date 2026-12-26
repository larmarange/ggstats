test_that("weighted medians give the usual result for equal weights", {
  for (n in c(3, 4)) {
    expect_equal(weighted.median(seq_len(n), rep(1, n)), median(seq_len(n)))
  }
  expect_equal(weighted.median(c(1, 5), c(1, 9)), 5)
})

test_that("type 2 averages only at a cumulative weight boundary", {
  x <- c(3, 1, 7)
  w <- c(2, 1, 3)
  p <- c(0, 1 / 6, 0.4, 0.5, 0.75, 1)
  expect_equal(
    unname(weighted.quantile(x, w, probs = p, type = 2)),
    quantile(rep(x, w), p, type = 2, names = FALSE)
  )
})

test_that("rescaling weights preserves type 2 boundaries", {
  expect_equal(weighted.median(1:3, c(1.1, 2.2, 3.3)), 2.5)
  expect_equal(weighted.median(1:100, rep(0.1, 100)), 50.5)
  expect_equal(
    unname(weighted.quantile(1:2, c(1, 1e-20), c(0, 1), type = 2)),
    c(1, 2)
  )
})

test_that("a one-count difference breaks a tie in large frequency tables", {
  x <- rep(c(1, 5), each = 5000)
  w <- rep(1e8, length(x))
  w[1] <- w[1] - 1
  expect_equal(weighted.median(x, w), 5)
})
