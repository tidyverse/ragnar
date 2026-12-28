test_that("embed_databricks() looks up credentials for each workspace", {
  skip_if_not_installed("ellmer")
  local_mocked_bindings(the = new.env()) # Start with an empty cache.

  seen <- character()
  default_workspace <- "https://default.example"
  local_mocked_bindings(
    default_databricks_credentials = function(workspace = default_workspace) {
      seen <<- c(seen, workspace)
      function() list()
    },
    .package = "ellmer"
  )
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"data":[{"embedding":[1,2]}]}')
    )
  })

  embed_databricks("hello", workspace = "https://a.example")
  embed_databricks("hello", workspace = "https://b.example")
  expect_identical(seen, c("https://a.example", "https://b.example"))
})
