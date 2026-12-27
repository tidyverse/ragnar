test_that("cached Databricks credentials helper still receives the workspace", {
  old <- the$default_databricks_credentials
  withr::defer(the$default_databricks_credentials <- old)

  seen <- character()
  the$default_databricks_credentials <- function(workspace) {
    seen <<- c(seen, workspace)
    function() list()
  }

  default_databricks_credentials("https://a.example")
  default_databricks_credentials("https://a.example")
  expect_identical(seen, c("https://a.example", "https://a.example"))
})
