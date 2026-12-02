test_that("vecseq() recycles shorter x or y inputs", {
  expect_identical(vecseq(1L, c(3L, 4L)), c(1:3, 1:4))
  expect_identical(vecseq(c(1L, 3L), 4L), c(1:4, 3:4))
})
