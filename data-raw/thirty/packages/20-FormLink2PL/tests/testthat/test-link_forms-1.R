test_that("Stocking-Lord results match eyeprocess", {
  reference <- data.frame(
    item = c("i1", "i2", "i3", "i4", "i5", "ref_only"),
    a = c(0.75, 1.05, 1.35, 0.90, 1.55, 1.10),
    b = c(-1.50, -0.70, 0.10, 0.85, 1.60, 0.40)
  )
  new <- data.frame(
    item = c("i1", "i2", "i3", "i4", "i5", "new_only"),
    a = c(0.91, 1.25, 1.64, 1.07, 1.87, 1.32),
    b = c(-1.58, -0.92, -0.23, 0.44, 1.09, 0.70)
  )
  grid <- seq(-3, 3, length.out = 61)

  actual <- link_forms(reference, new, theta = grid)
  expected <- eyeprocess::equate_irt_scales(
    reference, new, method = "stocking-lord", theta_grid = grid
  )

  expect_equal(actual$A, expected$A, tolerance = 0.02)
  expect_equal(actual$B, expected$B, tolerance = 0.02)
  expect_setequal(actual$anchors, intersect(reference$item, new$item))

  # Identify the new-form data frame by its item identifiers; its component
  # name is not specified in the plan.
  new_frames <- Filter(function(x) {
    is.data.frame(x) && all(c("item", "a", "b") %in% names(x)) &&
      nrow(x) == nrow(new) && setequal(x$item, new$item)
  }, actual)
  expect_length(new_frames, 1L)
  transformed <- new_frames[[1L]]
  oracle <- expected$transformed
  actual_order <- match(new$item, transformed$item)
  expected_order <- match(new$item, oracle$item)
  expect_false(anyNA(actual_order))
  expect_false(anyNA(expected_order))
  expect_equal(transformed$a[actual_order], oracle$a[expected_order], tolerance = 0.02)
  expect_equal(transformed$b[actual_order], oracle$b[expected_order], tolerance = 0.02)
})
