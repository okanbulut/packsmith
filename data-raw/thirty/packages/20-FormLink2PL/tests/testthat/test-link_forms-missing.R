test_that("missing item identifiers or parameters are errors on either form", {
  reference <- data.frame(
    item = c("i1", "i2", "i3", "i4", "ref_only"),
    a = c(0.8, 1.0, 1.2, 1.4, 1.1),
    b = c(-1.2, -0.4, 0.5, 1.3, 0.2)
  )
  new <- data.frame(
    item = c("i1", "i2", "i3", "i4", "new_only"),
    a = c(0.9, 1.1, 1.3, 1.5, 1.0),
    b = c(-1.1, -0.3, 0.6, 1.4, 0.3)
  )

  for (column in c("item", "a", "b")) {
    for (row in c(1L, 5L)) {
      bad_reference <- reference
      bad_reference[row, column] <- NA
      expect_error(link_forms(bad_reference, new))

      bad_new <- new
      bad_new[row, column] <- NA
      expect_error(link_forms(reference, bad_new))
    }
  }
})
