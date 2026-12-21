# Tells Shiny not to source R/*.R on its own: app.R sources every file it
# needs. Autoloading ran R/data_access.R twice, into two environments, so the
# app ended up with two copies of its connection and league state.
