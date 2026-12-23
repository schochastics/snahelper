test_that("create_attribute_df works without deprecated igraph calls", {
  skip_if_not_installed("igraph")
  local_op <- options(lifecycle_verbosity = "error")
  on.exit(options(local_op), add = TRUE)

  g <- igraph::make_ring(4)
  g <- igraph::set_vertex_attr(g, "label", value = letters[1:4])
  g <- igraph::set_edge_attr(g, "weight", value = 1:4)

  vdf <- snahelper:::create_attribute_df(g, "nodes")
  edf <- snahelper:::create_attribute_df(g, "edges")

  expect_s3_class(vdf, "data.frame")
  expect_equal(vdf$label, letters[1:4])
  expect_s3_class(edf, "data.frame")
  expect_equal(edf$weight, 1:4)
})

test_that("package namespace and code do not use deprecated igraph functions", {
  deprecated_igraph <- c(
    "add.edges",
    "add.vertices",
    "delete.vertices",
    "get.edge.attribute",
    "get.vertex.attribute",
    "graph.empty",
    "graph.strength",
    "is.directed",
    "is.igraph",
    "is.multiple",
    "is.weighted",
    "set.edge.attribute",
    "set.vertex.attribute"
  )

  ns_imports <- getNamespaceImports("snahelper")
  igraph_imports <- unlist(
    ns_imports[names(ns_imports) == "igraph" & lengths(ns_imports) == 1L],
    use.names = FALSE
  )
  expect_true(length(igraph_imports) > 0)
  expect_false(any(deprecated_igraph %in% igraph_imports))

  ns <- asNamespace("snahelper")
  objs <- ls(ns, all.names = TRUE)
  texts <- unlist(lapply(objs, function(nm) {
    val <- get(nm, envir = ns)
    if (is.function(val)) {
      paste(deparse(val), collapse = "\n")
    } else if (is.character(val)) {
      paste(val, collapse = "\n")
    } else {
      character(0)
    }
  }))
  combined <- paste(texts, collapse = "\n")

  for (fn in deprecated_igraph) {
    pat <- paste0("(^|[^A-Za-z0-9_.])", gsub("\\.", "\\\\.", fn), "\\(")
    expect_false(
      grepl(pat, combined),
      info = paste("Found deprecated igraph call:", fn)
    )
  }
})
