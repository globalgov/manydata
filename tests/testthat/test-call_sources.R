# Test call_ family of functions
test_that("call_sources() returns the correct output format", {
  so <- call_sources("emperors")
  expect_type(so, "list")
  # expect_length(so, 4)
  # expect_named(so, c('Dataset', 'Source', 'URL', 'Mapping'))
  expect_s3_class(so, "tbl")
})
test_that("call_sources() splits the package, datacube, and dataset", {
  expect_equal(.parse_cube("manystates::states$COW"),
               list(pkg = "manystates", datacube = "states", dataset = "COW"))
  expect_equal(.parse_cube("emperors"),
               list(pkg = NULL, datacube = "emperors", dataset = NULL))
})

test_that("call_sources() finds information with or without the package name", {
  expect_s3_class(call_sources(emperors), "tbl")
  expect_s3_class(call_sources(manydata::emperors), "tbl")
  expect_equal(nrow(call_sources(manydata::emperors$UNRV)), 1)
})

test_that("call_sources() says so when it finds no information", {
  old <- .manydata_cache$dependents
  .manydata_cache$dependents <- character(0)
  on.exit(.manydata_cache$dependents <- old)
  expect_message(out <- call_sources("not_a_datacube"), "not_a_datacube")
  expect_null(out)
  expect_message(call_sources("manydata::not_a_datacube"), "manydata")
})

test_that("call_citations() formats citations for the console and help pages", {
  expect_output(call_citations(emperors), "cite")
  expect_match(call_citations("emperors$UNRV", output = "help"), "^\\* ")
})

test_that("thisRequires() explains how to install a missing package", {
  expect_error(thisRequires("notapackage"), "install.packages")
})
