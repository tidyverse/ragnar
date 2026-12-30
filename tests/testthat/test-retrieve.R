system.time(test_that("retrieving works as expected, v1", {
  # The BUILD INDEX command for the VSS and BM25 extensions are multithreaded,
  # and still consume more CPU time than CRAN permits, even if we 'SET THREADS TO 1'.
  # CRAN complains:
  # > Running R code in 'testthat.R' had CPU time 2.6 times elapsed time
  # Unfortunately, this means we can't test properly on CRAN.
  skip_on_cran()
  skip_if_cant_load_duckdb_extensions()

  # Create a simple store and insert some chunks
  store <- ragnar_store_create(
    version = 1,
    embed = \(x) matrix(nrow = length(x), ncol = 100, stats::runif(100))
  )
  maybe_set_threads(store)
  chunks <- data.frame(
    text = c("foo", "bar", "faz")
  )
  ragnar_store_insert(store, chunks)
  ragnar_store_build_index(store)

  # Can retrieve with vss
  ret <- ragnar_retrieve_vss(store, "hello")
  expect_in("metric_value", names(ret))
  expect_in("metric_name", names(ret))
  expect_equal(nrow(ret), 3)
  # Expect that all columns from the schema (except for embedding)
  # to be in the result set
  expect_true(all(
    setdiff(names(store@schema), "embedding") %in% names(ret)
  ))

  # test edge case where top_k is larger than the number of entries
  # in the store
  ret <- ragnar_retrieve_vss(store, "hello", top_k = 10)
  expect_equal(nrow(ret), 3)

  # Can retrieve with bm25
  ret <- ragnar_retrieve_bm25(store, "foo")
  expect_in("metric_value", names(ret))
  expect_in("metric_name", names(ret))
  expect_equal(nrow(ret), 1)
  # Expect that all columns from the schema (except for embedding)
  # to be in the result set
  expect_true(all(
    setdiff(names(store@schema), "embedding") %in% names(ret)
  ))

  # Can retrieve using the combined method
  ret <- ragnar_retrieve_vss_and_bm25(store, "foo")
  expect_equal(nrow(ret), 3)

  # Can retrieve using ragnar_retrieve
  ret <- ragnar_retrieve(store, "foo")
  expect_equal(nrow(ret), 3)
}))


test_that("retrieving works as expected", {
  skip_on_cran() # See comment (above) in test-retrieve.R
  skip_if_cant_load_duckdb_extensions()
  # Create a simple store and insert some chunks
  store <- ragnar_store_create(
    embed = \(x) matrix(nrow = length(x), ncol = 100, stats::runif(100))
  )
  maybe_set_threads(store)

  # path <- system.file("README.md", package = "ragnar")
  # doc <- MarkdownDocument(readLines(path), path)
  doc <- MarkdownDocument(c("foo", "bar", "faz"), 'someorigin')
  chunks <- doc |> markdown_chunk(target_size = 4, target_overlap = 0)
  ragnar_store_insert(store, chunks)
  ragnar_store_build_index(store)

  # Can retrieve with vss
  ret <- ragnar_retrieve_vss(store, "hello")
  expect_in(
    c(
      "origin",
      "chunk_id",
      "start",
      "end",
      "text",
      "metric_value",
      "metric_value"
    ),
    names(ret)
  )
  expect_equal(nrow(ret), 3)
  # Expect that all columns from the schema (except for embedding)
  # to be in the result set
  expect_true(all(
    setdiff(names(store@schema), "embedding") %in% names(ret)
  ))

  # test edge case where top_k is larger than the number of entries
  # in the store
  ret <- ragnar_retrieve_vss(store, "hello", top_k = 100)
  expect_equal(nrow(ret), 3)
  expect_equal(order(ret$metric_value, decreasing = FALSE), seq_len(nrow(ret)))

  # Can retrieve with bm25
  ret <- ragnar_retrieve_bm25(store, "foo")
  expect_in("metric_value", names(ret))
  expect_in("metric_name", names(ret))
  expect_equal(nrow(ret), 1)
  # Expect that all columns from the schema (except for embedding)
  # to be in the result set
  expect_true(all(
    setdiff(names(store@schema), "embedding") %in% names(ret)
  ))
  expect_equal(order(ret$metric_value, decreasing = TRUE), seq_len(nrow(ret)))

  # Can retrieve using the combined method
  ret <- ragnar_retrieve_vss_and_bm25(store, "foo")
  expect_equal(nrow(ret), 3)

  # Can retrieve using ragnar_retrieve
  ret <- ragnar_retrieve(store, "foo")
  expect_equal(nrow(ret), 3)
})

test_that("document freshness fields do not change retrieval columns", {
  skip_on_cran()
  skip_if_cant_load_duckdb_extensions()

  store <- ragnar_store_create(
    embed = function(x) matrix(1, nrow = length(x), ncol = 2L),
    embedding_size = 2L
  )
  withr::defer(DBI::dbDisconnect(store@con, shutdown = TRUE))
  maybe_set_threads(store)
  ragnar_store_insert(
    store, MarkdownDocument("foo bar", origin = "document") |> markdown_chunk()
  )
  ragnar_store_build_index(store)
  columns <- c(DBI::dbListFields(store@con, "chunks"), "metric_name", "metric_value")

  retrieved <- ragnar_retrieve_vss(store, "foo")
  expect_setequal(names(retrieved), columns)
  retrieved <- ragnar_retrieve_vss(store, "foo", filter = origin == "document")
  expect_setequal(names(retrieved), columns)
})

test_that("deoverlapping empty retrieval results preserves the output schema", {
  skip_on_cran() # See comment (above) in test-retrieve.R
  skip_if_cant_load_duckdb_extensions()

  store <- ragnar_store_create(
    embed = \(x) matrix(1, nrow = length(x), ncol = 2)
  )
  chunks <- MarkdownDocument("foo bar", "someorigin") |> markdown_chunk()
  ragnar_store_insert(store, chunks)
  ragnar_store_build_index(store)

  retrieved <- ragnar_retrieve_vss(store, "foo")
  deoverlapped <- chunks_deoverlap(store, retrieved)
  expect_equal(nrow(deoverlapped), 1L)
  expect_identical(
    chunks_deoverlap(store, retrieved[0, ]),
    deoverlapped[0, ]
  )

  retrieved <- ragnar_retrieve(store, "foo")
  # Empty retrieval results have no score columns after pivoting by metric name.
  expected <- retrieved[0, setdiff(names(retrieved), c("cosine_distance", "bm25"))]
  expect_identical(ragnar_retrieve(store, "foo", filter = FALSE), expected)
})

test_that("retrieve works when the store contains documents without origin", {
  skip_on_cran() # See comment (above) in test-retrieve.R
  skip_if_cant_load_duckdb_extensions()

  doc <- r"(
  ## Foo

  In id aliquip labore fugiat nulla eu laboris amet id cupidatat sit excepteur officia.

  ## Bar

  Tempor culpa nostrud ipsum pariatur ad sint sit Lorem voluptate ullamco do amet laboris.
  )"

  # With this, chunks will not overlap.
  chunks <- markdown_chunk(
    doc,
    target_size = NA,
    segment_by_heading_levels = 2
  )

  store <- ragnar_store_create(embed = NULL)
  ragnar_store_insert(store, chunks)
  ragnar_store_build_index(store)

  ret <- ragnar_retrieve(store, "laboris")
  expect_equal(nrow(ret), 2)

  # Also test that deoverlaps works
  chunks <- markdown_chunk(
    doc,
    target_size = 100
  )

  store <- ragnar_store_create(embed = NULL)
  ragnar_store_insert(store, chunks)
  ragnar_store_build_index(store)

  # Expect that all chunks are retrieved and since they overlap they get collapsed.
  ret <- ragnar_retrieve(store, "laboris")
  expect_equal(nrow(ret), 1)
})

test_that("chunks_deoverlap() merges nested overlapping ranges", {
  skip_on_cran()
  skip_if_cant_load_duckdb_extensions()

  doc <- MarkdownDocument(
    paste(rep("abcdefghij", 20), collapse = ""),
    origin = "doc"
  )
  chunks <- MarkdownDocumentChunks(
    tibble::tibble(
      start = c(1L, 10L, 30L),
      end = c(100L, 20L, 40L),
      context = c("outer", "inner", "later"),
      text = substring(doc, c(1L, 10L, 30L), c(100L, 20L, 40L))
    ),
    document = doc
  )

  store <- ragnar_store_create(
    embed = \(x) matrix(1, nrow = length(x), ncol = 2)
  )
  ragnar_store_insert(store, chunks)
  ragnar_store_build_index(store)

  retrieved <- ragnar_retrieve(store, "abc", top_k = 5, deoverlap = FALSE)
  expect_equal(nrow(retrieved), 3L)

  deoverlapped <- chunks_deoverlap(store, retrieved)
  expect_equal(nrow(deoverlapped), 1L)
  expect_equal(deoverlapped$start, 1L)
  expect_equal(deoverlapped$end, 100L)
  expect_equal(deoverlapped$text, substring(as.character(doc), 1L, 100L))
})
