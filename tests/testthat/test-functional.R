# Functional tests: each family of functions is swept over the fixtures in
# helper-fixtures.R, and every member must keep the rules of its family.
# A new exported function with a family prefix is tested here without a new
# test. Where a member needs an argument that the others do not,
# add it to the argument map of its family rather than writing a one-off test.

# Scores ####
# Every score_*() function gives one number for a dataset,
# and one named number per dataset for a datacube.

test_that("every score_*() function gives one number per dataset", {
  for (fn in family("score_")) {
    for (cube in names(fx_cubes)) {
      out <- suppressMessages(get(fn)(fx_cubes[[cube]]))
      expect_true(is.numeric(out), label = paste(fn, "on", cube))
      expect_length(out, length(fx_cubes[[cube]]))
      expect_named(out, names(fx_cubes[[cube]]))
      one <- suppressMessages(get(fn)(fx_cubes[[cube]][[1]]))
      expect_length(one, 1)
    }
  }
})

# Resolving ####
# Every resolve_*() function gives one value per row,
# and a rule that picks a value picks one that a source gave.

picking_rules <- c("resolve_coalesce", "resolve_consensus", "resolve_max",
                   "resolve_min", "resolve_mode", "resolve_precision",
                   "resolve_random")

test_that("every resolve_*() function gives one value per row", {
  for (fn in family("resolve_")) {
    out <- suppressWarnings(get(fn)(fx_conflicts))
    expect_length(out, nrow(fx_conflicts))
  }
})

test_that("every picking rule picks a value that a source gave", {
  expect_setequal(intersect(picking_rules, family("resolve_")), picking_rules)
  for (fn in picking_rules) {
    out <- suppressWarnings(get(fn)(fx_conflicts))
    for (i in seq_len(nrow(fx_conflicts))) {
      given <- unlist(fx_conflicts[i, ])
      expect_true(is.na(out[[i]]) || as.numeric(out[[i]]) %in% given,
                  label = paste(fn, "row", i))
    }
  }
})

test_that("every resolve_*() function gives NA for a row with no values", {
  for (fn in family("resolve_")) {
    if (fn == "resolve_unite") next # gives "{}"
    out <- suppressWarnings(get(fn)(fx_conflicts))
    expect_true(is.na(out[[4]]), label = fn)
  }
})

# Comparing ####
# Every compare_*() function that takes a datacube accepts every fixture,
# whatever its key is called, and its result can be plotted.

cube_comparers <- c("compare_categories", "compare_dimensions",
                    "compare_missing", "compare_overlap")

test_that("every compare_*() function on datacubes accepts every fixture", {
  expect_setequal(setdiff(family("compare_"), c("compare_diff", "compare_new")),
                  cube_comparers)
  for (fn in cube_comparers) {
    for (cube in names(fx_cubes)) {
      args <- list(fx_cubes[[cube]])
      if ("key" %in% names(formals(fn)))
        args$key <- names(fx_cubes[[cube]][[1]])[1]
      label <- paste(fn, "on", cube)
      expect_no_warning(out <- suppressMessages(do.call(fn, args)),
                        message = label)
      expect_true(inherits(out, c(fn, "tbl_df")), label = label)
      if (!is.null(utils::getS3method("plot", fn, optional = TRUE))) {
        if (fn == "compare_overlap") skip_if_not_installed("ggVennDiagram")
        expect_s3_class(plot(out), "ggplot")
      }
    }
  }
})

test_that("compare_*() functions do not depend on the name of the key", {
  expect_equal(unclass(compare_overlap(fx_cube, key = "ID")),
               unclass(compare_overlap(fx_cube_key, key = "stateID")))
  expect_equal(compare_missing(fx_cube)$Missing,
               compare_missing(fx_cube_key)$Missing)
})

test_that("compare_missing() gives one class per variable", {
  out <- compare_missing(fx_cube)
  expect_equal(out$Class[out$Variable == "Begin"], c("mdate", "mdate"))
  expect_equal(out$Class[out$Variable == "Value"], c("numeric", "numeric"))
})

# Consolidating ####
# consolidate() gives one row per unit, with the units the join implies,
# for every resolve_*() rule and every fixture.

test_that("consolidate() keeps the units that each join implies", {
  units <- list(full = c("a", "b", "c", "d"), inner = c("b", "c"),
                left = c("a", "b", "c"))
  for (cube in c("fx_cube", "fx_cube_key")) {
    key <- names(fx_cubes[[cube]][[1]])[1]
    for (join in names(units)) {
      out <- suppressMessages(consolidate(fx_cubes[[cube]], join = join,
                                          key = key))
      expect_setequal(out[[key]], units[[join]])
      expect_false(anyDuplicated(out[[key]]) > 0)
      expect_setequal(names(out), names(fx_cubes[[cube]][[1]]))
    }
  }
})

test_that("consolidate() accepts every resolve_*() rule", {
  for (fn in family("resolve_")) {
    rule <- sub("resolve_", "", fn)
    out <- suppressWarnings(suppressMessages(
      consolidate(fx_cube, key = "ID", resolve = c(Value = rule))))
    expect_equal(nrow(out), 4, label = rule)
    expect_length(out$Value, 4)
  }
})
