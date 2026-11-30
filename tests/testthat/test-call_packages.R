test_that("get_latest_release() reads from the session cache", {
  key <- "https://api.github.com/repos/globalgov/manyfake/releases/latest"
  old <- .manydata_cache$github
  on.exit(.manydata_cache$github <- old)
  .manydata_cache$github <- list()
  .manydata_cache$github[[key]] <- list(tag_name = "v1.2.3")
  expect_equal(get_latest_release("globalgov/manyfake"), "1.2.3")
})
