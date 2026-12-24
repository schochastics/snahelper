test_that("Netreader code for an adjacency matrix rebuilds the weighted network", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("0,3,0", "0,0,2", "0,0,0"), path)
  server <- gadget_server(snahelper:::Netreader)
  rv <- environment(server)$rv
  shiny::testServer(server, {
    rv$pathN <- path
    session$setInputs(quotes = FALSE, rownames = FALSE, colnames = FALSE, valsep = ",",
                      readfct = "adjacency matrix", directed = TRUE)
    session$setInputs(readit = 1)

    env <- new.env()
    eval(parse(text = rv$code), env)
    expect_equal(igraph::ecount(env$g), 2)
    expect_equal(igraph::E(env$g)$weight, c(3, 2))
  })
})
