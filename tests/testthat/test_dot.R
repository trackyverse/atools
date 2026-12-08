# ----- test .comma() ------
test_that(".comma() returns the object when length is 1", {
  out <- .comma(LETTERS[1])
  expect_equal(out, "A")
  expect_equal(length(out), 1)
})

test_that(".comma() returns the object when length is = 2", {
  out <- .comma(LETTERS[1:2])
  expect_equal(out, c("A and B"))
  expect_equal(length(out), 1)
})

test_that(".comma() returns the object when length is > 2", {
  out <- .comma(LETTERS[1:3])
  expect_equal(out, c("A, B, and C"))
  expect_equal(length(out), 1)
})

test_that(".comma() returns the object when length is > 2", {
  out <- .comma(LETTERS[1:3], max_i = 2)
  expect_equal(out, c("A, B, and 1 other"))
  expect_equal(length(out), 1)
})

test_that(".comma() returns the object when length is > 2", {
  out <- .comma(LETTERS[1:4], max_i = 2)
  expect_equal(out, c("A, B, and 2 others"))
  expect_equal(length(out), 1)
})

test_that(".comma() returns the object when length is > 2", {
  out <- .comma(LETTERS[1:4], max_i = 1)
  expect_equal(out, c("A and 3 others"))
  expect_equal(length(out), 1)
})

test_that(".comma() returns the object when length is > 2", {
  out <- .comma(LETTERS[1:2], max_i = 1)
  expect_equal(out, c("A and 1 other"))
  expect_equal(length(out), 1)
})

test_that(".comma() returns the object when length is > 2", {
  out <- .comma(LETTERS[1], max_i = 1)
  expect_equal(out, c("A"))
  expect_equal(length(out), 1)
})
# ------ end of test for .comma -----
# ----- start to test  .dyn_round() ------

test_that('.dyn_round rounds properly', {
  val <- .dyn_round(1.323)
  expect_equal(val, 1.32)
})

test_that('.dyn_round rounds properly when 0 and max = 10', {
  val <- .dyn_round(0)
  expect_equal(val, "<0.0000000001")
})

test_that('.dyn_round rounds properly when 0 and max = 1', {
  val <- .dyn_round(0, max = 1)
  expect_equal(val, "<0.1")
})

# ------ end of test for .dyn_round() -----