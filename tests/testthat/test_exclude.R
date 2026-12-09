# ----- test exclude() ------
test_that("exclude() errors when slot is not one of the correct slots", {
  expect_error(
    exclude(example_ato, slot = "log"),
    regexp = paste(
      "should be one of",
      toString(dQuote(c("ani", "dep", "det", "tag", "obs")))
    ),
    fixed = TRUE
  )
})
test_that("exclude() errors when object is not ATO", {
  expect_error(
    exclude(data.frame(a = 1:10), slot = "tag"),
    fixed = TRUE,
    "input is not an ATO object."
  )
})

test_that("exclude() errors when object is not ATO", {
  expect_error(
    exclude(example_ato, slot = "obs"),
    fixed = TRUE,
    "The following slot is empty: obs"
  )
})

test_that("exclude() errors when object is not ATO", {
  expect_error(
    exclude(example_ato, slot = "obs"),
    fixed = TRUE,
    "The following slot is empty: obs"
  )
})
test_that("exclude() when not given checks excludes an entire slot", {
  test_env <- new.env()
  test_env$object <- example_ato

  to_run <- paste0("object@", "ani", " <- ATO::.ATO_", "ani")
  out <- eval(expr = parse(text = to_run), envir = test_env)

  expect_equal(
    exclude(example_ato, slot = "ani")@ani,
    out
  )
})


test_that("exclude() when given checks exclude properly", {
  expect_message(
    exclude(example_ato, "ani", animal = c("4450", "4451")),
    "M: Rendered 2 animals (3.33%) invalid.",
    fixed = TRUE
  )
})


# ----- end of test for exclude() -----
# ----- start of tests for exclude_orphan_det -----
test_that("exclude_orphan_det() errors when not an ATO", {
  expect_error(
    exclude_orphan_dets(data.frame(a = 1:10)),
    "input is not an ATO object.",
    fixed = TRUE
  )
})
test_that("exclude_orphan_det() errors when not an det isn't present", {
  expect_error(
    exclude_orphan_dets(init_ato(ani = ani(example_ato)[1:10, ])),
    "The following slot is empty: det",
    fixed = TRUE
  )
})

test_that("exclude_orphan_det() properly excludes", {
  test_ato <- init_ato(
    ani = ani(example_ato)[1:4, ],
    det = det(example_ato)[1000:1010, ],
    dep = dep(example_ato)[1, ]
  )
  expect_message(
    exclude_orphan_dets(test_ato),
    "M: Rendered 11 detections (100%) invalid.",
    fixed = TRUE
  )
})
