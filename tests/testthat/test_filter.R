# ------ start of test for filter() --------
test_that("filter() errors properly when slot provided is wrong", {
  expect_error(
    filter(object = example_ato, slot = "log"),
    regexp = paste(
      "should be one of",
      toString(dQuote(c("ani", "dep", "det", "tag", "obs")))
    ),
    fixed = TRUE
  )
})

test_that("filter() errors properly when object isn't an ATO object", {
  expect_error(
    filter(object = data.frame(a = 1, b = 2), slot = "ani"),
    "input is not an ATO object.",
    fixed = TRUE
  )
})

test_that("filter() errors properly when slot is empty", {
  expect_error(
    filter(object = example_ato, slot = "obs"),
    "The following slot is empty: obs",
    fixed = TRUE
  )
})
test_that("filter() errors properly when no filtering applied", {
  expect_error(
    filter(object = example_ato, slot = "ani"),
    "No filtering arguments provided.",
    fixed = TRUE
  )
})

# test_that("filter() properly filters", {
#   expect_error(
#     filter(
#       object = example_ato,
#       slot = "ani",
#       checks = list(
#         animal = c("4532", "45323")
#       )
#     ),

#   )
# })
# ----- end test for filter() -----
# ----- start test for create_filter_vec() ------

test_that("create_filter_vec() produces correct error when supplied to wrong type of data to filter", {
  expect_error(
    create_filter_vec(
      example_ato,
      slot = "ani",
      checks = list(
        animal = c(1323)
      )
    ),
    "data in animal (character) is not of the same class as the provided filtering values (numeric). Please modify the class of the filtering values.",
    fixed = TRUE
  )
})

test_that("create_filter_vec() produces correct warning when needing to skip", {
  expect_warning(
    create_filter_vec(
      example_ato,
      slot = "ani",
      checks = list(
        a = "a",
        animal = "animal"
      )
    ),
    "Variable a not found in @ani. Skipping",
    fixed = TRUE
  )
})

test_that("create_filter_vec() produces correct error when columns not found", {
  expect_error(
    create_filter_vec(
      example_ato,
      slot = "ani",
      checks = list(
        a = "a"
      )
    ),
    "None of the requested variables exist in @ani.",
    fixed = TRUE
  )
})

test_that("check_filter_vec() uses the proper chcker when data.table is present", {
  ato_table_type_global()
  ani_df <- as.data.frame(ani(example_ato))
  dep_df <- as.data.frame(dep(example_ato))

  if ("data.table" %in% utils::installed.packages()) {
    ani_dt <- make_ani(
      animal = ani_df$animal,
      release_datetime = ani_df$release_datetime,
      tbl = "data.table"
    )
  }

  if ("data.table" %in% utils::installed.packages()) {
    dep_dt <- make_dep(
      deploy_datetime = dep_df$deploy_datetime,
      recover_datetime = dep_df$recover_datetime,
      tbl = "data.table",
    ) |>
      suppressWarnings()
  }

  ato_table_type_global("data.table")
  test_ato_dt <- init_ato(ani = ani_dt, dep = dep_dt) |>
    suppressWarnings()

  expect_warning(
    create_filter_vec(
      test_ato_dt,
      slot = "ani",
      checks = list(
        a = "a",
        animal = "4532"
      )
    ),
    "Variable a not found in @ani. Skipping",
    fixed = TRUE
  )
  ato_table_type_global("data.frame")
})

test_that("create_filter_vec() properly filters when given a numeric", {
  expect_equal(
    create_filter_vec(
      example_ato,
      slot = "ani",
      checks = list(
        n_det = c(32, 54)
      )
    ),
    c(
      rep(FALSE, 47),
      TRUE,
      rep(FALSE, 3),
      TRUE,
      FALSE,
      FALSE,
      TRUE,
      rep(FALSE, 5)
    )
  )
})

test_that("create_filter_vec() properly filters when given NA", {
  expect_equal(
    create_filter_vec(
      example_ato,
      slot = "ani",
      checks = list(
        valid = NA
      )
    ),
    rep(FALSE, nrow(example_ato@ani))
  )
})

# ----- end test for create_filter_vec() ------
# ----- start test for .apply_filter() ------

test_that(".apply_filter() applies filter and provides message when exclude = TRUE", {
  tv <- create_filter_vec(
    example_ato,
    slot = "ani",
    checks = list(
      n_det = c(32, 54)
    )
  )

  expect_message(
    .apply_filter(
      object = example_ato,
      filter_vec = tv,
      exclude = TRUE,
      slot = "ani"
    ),
    "M: Rendered 3 animals (5%) invalid.",
    fixed = TRUE
  )
})
test_that(".apply_filter() applies filter and provides message when exclude = FALSE", {
  tv <- create_filter_vec(
    example_ato,
    slot = "ani",
    checks = list(
      n_det = c(32, 54)
    )
  )

  expect_message(
    .apply_filter(
      object = example_ato,
      filter_vec = tv,
      exclude = FALSE,
      slot = "ani"
    ),
    "M: 3 animals (5%) remain valid.",
    fixed = TRUE
  )
})
