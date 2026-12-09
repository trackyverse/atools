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

test_that("filter() properly filters", {
  expect_message(
    filter(
      object = example_ato,
      slot = "ani",
      animal = c("4450", "4451")
    ),
    "M: 2 animals (3.33%) remain valid.",
    fixed = TRUE
  )
  ani_fv <- filter(
    object = example_ato,
    slot = "ani",
    animal = c("4450", "4451")
  )
  example_ato@ani$valid <- c(TRUE, TRUE, rep(FALSE, 58))
  example_ato@ani$n_tag <- c(1, 1, rep(0, 58))

  expect_equal(
    ani_fv@ani,
    example_ato@ani,
  )
})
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
test_that(".apply_filter() returns message stating no match when filter_vec is FALSE and 
exclude is TRUE", {
  expect_message(
    .apply_filter(
      object = example_ato,
      filter_vec = rep(FALSE, 60),
      exclude = TRUE,
      slot = "ani"
    ),
    "M: No animals match the exclusion criteria.",
    fixed = TRUE
  )
})

test_that(".apply_filter() returns message stating no match when filter_vec is FALSE and 
exclude is FALSE", {
  expect_message(
    .apply_filter(
      object = example_ato,
      filter_vec = rep(TRUE, 60),
      exclude = FALSE,
      slot = "ani"
    ),
    "M: All animals match the filtering criteria.",
    fixed = TRUE
  )
})

test_that(".apply_filter() returns message for @ani when all removed", {
  expect_message(
    .apply_filter(
      object = example_ato,
      filter_vec = rep(TRUE, 60),
      exclude = TRUE,
      slot = "ani",
      hard = TRUE
    ),
    "M: Removed 60 animals (100%).",
    fixed = TRUE
  )
})
test_that(".apply_filter() returns message for @ani when exclude = FALSE and not all present and hard = TRUE", {
  test_ato <- init_ato(
    ani = get_ani(example_ato)
  )
  expect_message(
    .apply_filter(
      object = test_ato,
      filter_vec = c(rep(TRUE, 40), rep(FALSE, 20)),
      exclude = FALSE,
      slot = "ani",
      hard = TRUE
    ),
    "M: Subset 40 animals (66.67%).",
    fixed = TRUE
  )
})
test_that(".apply_filter() returns message for @dep when exclude = FALSE and not all present and hard = TRUE", {
  test_ato <- init_ato(
    dep = get_dep(example_ato)
  )
  expect_message(
    .apply_filter(
      object = test_ato,
      filter_vec = c(rep(TRUE, 11), rep(FALSE, 11)),
      exclude = FALSE,
      slot = "dep",
      hard = TRUE
    ),
    "M: Subset 11 deployments (64.71%).",
    fixed = TRUE
  )
})

test_that(".apply_filter() returns message for @det when exclude = FALSE and not all present and hard = TRUE", {
  test_ato <- init_ato(
    det = get_det(example_ato)[1:10, ]
  )
  expect_message(
    .apply_filter(
      object = test_ato,
      filter_vec = c(rep(TRUE, 5), rep(FALSE, 5)),
      exclude = FALSE,
      slot = "det",
      hard = TRUE
    ),
    "M: Subset 5 detections (50%).",
    fixed = TRUE
  )
})
test_that(".apply_filter() returns message for @tag when exclude = FALSE and not all present and hard = TRUE", {
  test_ato <- init_ato(
    tag = get_tag(example_ato)[1:10, ]
  )
  expect_message(
    .apply_filter(
      object = test_ato,
      filter_vec = c(rep(TRUE, 5), rep(FALSE, 5)),
      exclude = FALSE,
      slot = "tag",
      hard = TRUE
    ),
    "M: Subset 5 tags (50%).",
    fixed = TRUE
  )
})
test_that(".apply_filter() returns message for @obs when exclude = FALSE and not all present and hard = TRUE", {
  test_ato <- init_ato(
    obs = make_obs(
      datetime = c(
        rep(as.POSIXct("2026-12-07 12:00:00", tz = "Europe/Copenhagen"), 8)
      ),
      transmitter = tag(example_ato)$transmitter[1:4],
      animal = ani(example_ato)$animal[1:4],
      terminal = c(rep(FALSE, 8)),
      ani_match = c(rep(1, 4), 2, 3, 4, 5),
      tz = "Europe/Copenhagen"
    )
  )

  expect_message(
    .apply_filter(
      object = test_ato,
      filter_vec = c(rep(TRUE, 2), rep(FALSE, 6)),
      exclude = FALSE,
      slot = "obs",
      hard = TRUE
    ),
    "M: Subset 2 observations (25%).",
    fixed = TRUE
  )
})

test_that(".apply_filter() returns message for @tag when exclude = FALSE and not all present and hard = FALSE", {
  test_ato <- init_ato(
    tag = get_tag(example_ato)[1:10, ]
  )
  expect_message(
    .apply_filter(
      object = test_ato,
      filter_vec = c(rep(TRUE, 5), rep(FALSE, 5)),
      exclude = FALSE,
      slot = "tag",
      hard = FALSE
    ),
    "M: 5 tags (50%) remain valid.",
    fixed = TRUE
  )
})
# ----- end test test for .apply_filter() ------
# ----- start test test for filter_ping_dev() ------

test_that("filter_ping_dev() to message when @det not present", {
  x <- init_ato(
    ani = get_ani(example_ato)[1:10, ]
  )

  expect_message(
    filter_ping_dev(x, bands = c(1:10), grace = 1),
    "M: No detections to filter.",
    fixed = TRUE
  )
})


# ----- end test test for filter_ping_dev() ------
# ----- start test test for filter_targeted() ------

test_that("filter_targeted() errors when @tag and @dep fail to be present", {
  x <- init_ato()

  expect_error(
    filter_targeted(x),
    "Both the tag and the dep slotes are empty. Can't filter.",
    fixed = TRUE
  )
})

test_that("filter_targeted() messages when filter transmitters in @tag and @dep", {
  expect_message(
    filter_targeted(example_ato),
    "M: All detections match the filtering criteria.",
    fixed = TRUE
  )
  expect_message(
    filter_targeted(example_ato),
    "M: No observations to filter.",
    fixed = TRUE
  )
})

test_that("filter_targeted() filters properly for @det", {
  x <- init_ato(
    ani = get_ani(example_ato)[1:10, ],
    tag = get_tag(example_ato)[1:5, ],
    dep = get_dep(example_ato)[1:10, ],
    det = get_det(example_ato)[1:10, ]
  )

  test_ato <- filter_targeted(x)

  test_ato2 <- filter(
    x,
    slot = "det",
    transmitter = c(x@tag$transmitter, x@dep$transmitter)
  )

  expect_equal(
    test_ato,
    test_ato2
  )
})

test_that("filter_targeted() messages properly for @det", {
  x <- init_ato(
    ani = get_ani(example_ato)[1:10, ],
    tag = get_tag(example_ato)[1:5, ],
    dep = get_dep(example_ato)[1:10, ]
  )
  expect_message(
    filter_targeted(x),
    "M: No detections to filter.",
    fixed = TRUE
  )
})


test_that("filter_targeted() filters properly for @obs", {
  ob <- make_obs(
    datetime = example_ato@det$datetime[1:10],
    transmitter = example_ato@tag$transmitter[1:10],
    animal = example_ato@tag$animal[1:10],
    terminal = rep(FALSE, 10),
    tz = "Europe/Copenhagen"
  )

  x <- init_ato(
    ani = get_ani(example_ato)[1:10, ],
    tag = get_tag(example_ato)[1:5, ],
    dep = get_dep(example_ato)[1:10, ],
    obs = ob
  )

  test_ato <- filter_targeted(x)

  test_ato2 <- filter(
    x,
    slot = "obs",
    transmitter = c(x@tag$transmitter, x@dep$transmitter)
  )

  expect_equal(
    test_ato,
    test_ato2
  )
})


# ----- end test test for filter_targeted() ------
# ----- start test test for filter_datetime() ------

test_that("filter_date_time() filters properly when ato has @det ", {
  test_ato <- filter_datetime(
    example_ato,
    from = "2018-04-21 09:00:00",
    to = "2018-04-23 09:00:00"
  )

  test_ato2 <- filter(
    example_ato,
    slot = "det",
    datetime = c(
      as.POSIXct("2018-04-21 09:00:00", tz = "Europe/Copenhagen"),
      as.POSIXct("2018-04-23 09:00:00", tz = "Europe/Copenhagen")
    )
  )
  expect_equal(
    test_ato,
    test_ato2
  )
})


test_that("filter_date_time() filters properly when ato has @obs", {
  x <- make_obs(
    datetime = seq.POSIXt(
      as.POSIXct("2026-11-25 09:00:00", tz = "Europe/Copenhagen"),
      as.POSIXct("2026-12-10 09:00:00", tz = "Europe/Copenhagen"),
      length.out = 10
    ),
    transmitter = c(paste0(LETTERS[1:5], "-", 1:5), rep(NA, 5)),
    animal = c(rep(NA, 5), letters[6:10]),
    terminal = rep(FALSE, 10),
    tz = "Europe/Copenhagen"
  )

  test_ato <- init_ato(
    obs = x
  )

  test_ato_filter <- filter_datetime(
    test_ato,
    from = "2026-11-30 09:00:00",
    to = "2026-12-02 09:00:00"
  )

  test_ato2 <- filter(
    test_ato,
    slot = "obs",
    datetime = c(
      as.POSIXct("2026-11-30 09:00:00", tz = "Europe/Copenhagen"),
      as.POSIXct("2026-12-02 09:00:00", tz = "Europe/Copenhagen")
    )
  )
  expect_equal(
    test_ato_filter,
    test_ato2
  )

  expect_message(
    filter_datetime(
      test_ato,
      from = "2026-11-30 09:00:00",
      to = "2026-12-02 09:00:00"
    ),
    "M: No detections to filter.",
    fixed = TRUE
  )
  expect_message(
    filter_datetime(
      test_ato,
      from = "2026-11-30 09:00:00",
      to = "2026-12-02 09:00:00"
    ),
    "M: 2 observations (20%) remain valid.",
    fixed = TRUE
  )
})


test_that("filter_date_time() messages when filtering properly", {
  expect_message(
    filter_datetime(
      example_ato,
      from = "2018-04-21 09:00:00",
      to = "2018-04-23 09:00:00",
    ),
    "M: 2651 detections (18.23%) remain valid.",
    fixed = TRUE
  )
  expect_message(
    filter_datetime(
      example_ato,
      from = "2018-04-21 09:00:00",
      to = "2018-04-23 09:00:00",
    ),
    "M: No observations to filter.",
    fixed = TRUE
  )
})


test_that("filter_date_time() messages when no obs present", {
  test_ato <- init_ato(
    ani = get_ani(example_ato)[1:10, ]
  )
  expect_message(
    filter_datetime(
      test_ato,
      from = "2018-04-21 09:00:00",
      to = "2018-04-23 09:00:00",
    ),
    "M: No detections to filter.",
    fixed = TRUE
  )
})
# ----- end test test for filter_datetime() ------
# ----- start test test for filter_reset() ------
test_that("filter_reset() errors if not an ATO object", {
  expect_error(
    filter_reset(
      object = data.frame(a = 1:10)
    ),
    "input is not an ATO object.",
    fixed = TRUE
  )
})

test_that("filter_reset() changes valid back to TRUE ", {
  test_ato <- example_ato

  test_ato@ani$valid <- c(rep(FALSE, 40), rep(TRUE, 20))

  expect_equal(
    filter_reset(
      object = test_ato
    ),
    example_ato
  )
})
# ----- end test test for filter_reset() ------
