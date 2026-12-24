test_that("Netreader code for attributes matched by name runs", {
  edges <- chartr("\\", "/", tempfile(fileext = ".csv"))
  writeLines(c("a,b", "b,c"), edges)
  attrs <- chartr("\\", "/", tempfile(fileext = ".csv"))
  writeLines(c("name,age", "c,30", "a,10", "b,20"), attrs)
  server <- gadget_server(snahelper:::Netreader)
  rv <- environment(server)$rv
  shiny::testServer(server, {
    rv$pathN <- edges
    session$setInputs(quotes = FALSE, rownames = FALSE, colnames = FALSE, valsep = ",",
                      readfct = "edgelist", directed = FALSE)
    session$setInputs(readit = 1)
    rv$pathA <- attrs
    session$setInputs(quotesA = FALSE, colnamesA = TRUE, valsepA = ",")
    session$setInputs(readitA = 1)

    env <- new.env()
    eval(parse(text = rv$code), env)
    expect_equal(igraph::V(env$g)$age, c(10, 20, 30))
  })
})
