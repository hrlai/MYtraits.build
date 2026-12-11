# Start the value audit app. Run from the repository root:
#   uvr run inst/notes/value_audit/run.R
# Then open the printed address in Firefox: its PDF viewer reads the #page and
# #search parts of the address, which the app uses to move to each row.
port <- 8765
message("Open http://127.0.0.1:", port, " in Firefox. Stop with Ctrl+C.")
shiny::runApp("inst/notes/value_audit", port = port, launch.browser = FALSE)
