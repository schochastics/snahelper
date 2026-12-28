test_that("the inserted code runs with 'Show NodeIDs' checked", {
    app <- NULL
    inserted <- NULL
    local_mocked_bindings(
        runGadget = function(ui, server, ...) app <<- shiny::shinyApp(ui, server),
        stopApp = function(...) NULL,
        .package = "snahelper"
    )
    local_mocked_bindings(
        insertText = function(text, ...) inserted <<- text,
        .package = "rstudioapi"
    )
    assign("snahelper_g", igraph::make_ring(5), envir = .GlobalEnv)
    on.exit(rm("snahelper_g", envir = .GlobalEnv))
    SNAhelper("snahelper_g")

    shiny::testServer(app, {
        session$setInputs(
            nodeColAttr = "None", nodeColAttrD = "None", nodeSizeAttr = "None",
            nodeLabelAttr = "None", edgeColAttr = "None", edgeColAttrD = "None",
            edgeSizeAttr = "None", edgeAlphaAttr = "None",
            nodeColMan = "gray66", nodeBorderColMan = "black", edgeColMan = "gray66",
            nodeSizeMan = 5, nodeBorderSizeMan = 0.5, edgeSizeMan = 0.8,
            edgeAlphaMan = 1, legendPos = "bottom", showLabs = TRUE
        )
        session$setInputs(done = 1)
    })

    expect_false(any(grepl("rv$", inserted, fixed = TRUE)))
    env <- new.env()
    assign("snahelper_g", igraph::make_ring(5), envir = env)
    plot <- eval(parse(text = inserted), env)
    expect_s3_class(plot, "ggplot")
})
