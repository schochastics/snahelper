test_that("Componentlayouter places and transforms a component with one node", {
  assign("snahelper_test_graph", igraph::make_graph(c(1, 2), n = 3, directed = FALSE),
         envir = .GlobalEnv)
  on.exit(rm("snahelper_test_graph", envir = .GlobalEnv), add = TRUE)
  server <- gadget_server(snahelper:::Componentlayouter, "snahelper_test_graph")
  rv <- environment(server)$rv
  shiny::testServer(server, {
    session$setInputs(compId = "2", ggforce = FALSE)
    session$setInputs(move = list(x = 4, y = 6))
    expect_equal(unname(rv$xy[3, ]), c(4, 6))
    expect_error(output$Graph1, NA)
    expect_error(output$Graph2, NA)

    session$setInputs(rotateL = 1)
    session$setInputs(rotateR = 1)
    session$setInputs(shrink = 1)
    session$setInputs(grow = 1)
    expect_false(session$isClosed())
    expect_equal(unname(rv$xy[3, ]), c(4, 6))
  })
})
