test_that("get_latest_release() reads from the session cache", {
  key <- "https://api.github.com/repos/globalgov/manyfake/releases/latest"
  old <- .manydata_cache$github
  on.exit(.manydata_cache$github <- old)
  .manydata_cache$github <- list()
  .manydata_cache$github[[key]] <- list(tag_name = "v1.2.3")
  expect_equal(get_latest_release("globalgov/manyfake"), "1.2.3")
})

# A response as httr::GET() gives it, without the network
fake_response <- function(status = 200, body = "{}", headers = list()) {
  structure(list(url = "https://api.github.com/test", status_code = status,
                 headers = structure(headers, class = c("insensitive", "list")),
                 content = charToRaw(body)),
            class = "response")
}

local_github <- function(response, env = parent.frame()) {
  calls <- new.env()
  calls$n <- 0
  local_mocked_bindings(GET = function(...) {
    calls$n <- calls$n + 1
    calls$args <- list(...)
    response
  }, .package = "httr", .env = env)
  .manydata_cache$github <- list()
  calls
}

test_that(".github_get() reads JSON, and keeps it for the session", {
  calls <- local_github(fake_response(body = '{"tag_name": "v2.0.0"}'))
  expect_equal(.github_get("https://api.github.com/x")$tag_name, "v2.0.0")
  expect_equal(.github_get("https://api.github.com/x")$tag_name, "v2.0.0")
  expect_equal(calls$n, 1)
})

test_that(".github_get() sends a token where one is set", {
  calls <- local_github(fake_response())
  old <- Sys.getenv(c("GITHUB_PAT", "GITHUB_TOKEN"), unset = NA)
  on.exit(for (v in names(old)) {
    if (is.na(old[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(old[v]))
  })
  Sys.setenv(GITHUB_PAT = "abc", GITHUB_TOKEN = "")
  .github_get("https://api.github.com/x")
  expect_equal(calls$args[[3]]$headers[["Authorization"]], "token abc")
})

test_that(".github_get() explains the rate limit and other failures", {
  local_github(fake_response(403, headers = list(
    `x-ratelimit-remaining` = "0", `x-ratelimit-reset` = "0")))
  expect_error(.github_get("https://api.github.com/x"), "rate limit")
  local_github(fake_response(500))
  expect_error(.github_get("https://api.github.com/x"), "500")
})

test_that("get_latest_release() calls a package without a release Unreleased", {
  local_github(fake_response(404))
  expect_equal(get_latest_release("globalgov/manyfake"), "Unreleased")
})

test_that("call_packages() lists the packages without asking where nobody can answer", {
  local_mocked_bindings(
    .github_get = function(url, ...) {
      data.frame(name = c("manyone", "manytwo"),
                 full_name = c("globalgov/manyone", "globalgov/manytwo"),
                 description = c("One", "Two"))
    },
    get_latest_release = function(full_name) c("1.0.0", "2.0.0"),
    .installed_version = function(pkg) if (pkg == "manyone") "1.0.0" else NA_character_,
    .install_many = function(...) stop("nothing should be installed"))
  expect_output(suppressMessages(call_packages()), "manytwo")
})

test_that(".install_many() names the package that failed", {
  local_mocked_bindings(install_github = function(...) stop("no network"),
                        .package = "remotes")
  expect_error(.install_many("globalgov/manyfake"), "manyfake")
})
