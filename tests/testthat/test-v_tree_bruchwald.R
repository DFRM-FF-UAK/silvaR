# tests/testthat/test-v_tree_bruchwald-V2.R
# Regression test for the V2 height bug in v_tree_bruchwald().
# V2 species (MD, OS, GB, TP, LP, CZR) must use the height of each tree,
# not the height of the first tree passed in the call.

vol_test <- function(species, dbh, height) {
  n <- length(dbh)
  v_tree_bruchwald(plot_id = rep(1, n), tree_id = seq_len(n), species = species,
                   age = rep(80, n), layer = rep(1, n), dbh = dbh, height = height,
                   origin = "L")
}

test_that("V2 volume uses each tree's own height (GB, closed form)", {
  b <- (-0.016008 + 0.006824 * 30)^2
  expect_equal(vol_test(c("GB", "GB"), c(30, 30), c(15, 30)), c(b * 15, b * 30))
})

test_that("V2 volume does not depend on the other trees in the call", {
  sp  <- c("MD", "OS", "OS", "GB", "GB", "GB", "TP", "LP", "LP", "CZR")
  dbh <- c( 30,   30,   50,   30,   48,   55,   30,   30,   40,   30)
  h   <- c( 24,   20,   26,   22,   28,   31,   25,   21,   27,   18)
  single <- mapply(function(s, d, x) vol_test(s, d, x), sp, dbh, h, USE.NAMES = FALSE)
  expect_equal(vol_test(sp, dbh, h), single)
  expect_equal(rev(vol_test(rev(sp), rev(dbh), rev(h))), single)
})

test_that("V2 volume increases with height for the same dbh", {
  for (s in c("MD", "OS", "GB", "TP", "LP", "CZR")) {
    v <- vol_test(c(s, s), c(30, 30), c(15, 30))
    expect_true(v[2] > v[1], info = s)
  }
})
