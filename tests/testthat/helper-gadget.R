# Returns the server function that a gadget passes to runGadget()
gadget_server <- function(gadget, ...) {
  server_fn <- NULL
  local_mocked_bindings(
    runGadget = function(app, server, ...) server_fn <<- server,
    .package = "snahelper"
  )
  gadget(...)
  server_fn
}
