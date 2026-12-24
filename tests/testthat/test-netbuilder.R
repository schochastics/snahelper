test_that("Netbuilder keeps isolated vertices when the direction changes", {
  server <- gadget_server(snahelper:::Netbuilder)
  rv <- environment(server)$rv
  shiny::testServer(server, {
    for (x in 1:3) session$setInputs(add_vertex = list(x = x, y = 1))
    session$setInputs(add_edge = list(x = 1, y = 1))
    session$setInputs(add_edge = list(x = 2, y = 1))

    session$setInputs(makeD = 1)
    expect_true(igraph::is_directed(rv$g))
    expect_equal(igraph::vcount(rv$g), 3)
    expect_equal(igraph::as_edgelist(rv$g), matrix(c(1, 2), 1))

    session$setInputs(makeU = 1)
    expect_false(igraph::is_directed(rv$g))
    expect_equal(igraph::vcount(rv$g), 3)
  })
})
