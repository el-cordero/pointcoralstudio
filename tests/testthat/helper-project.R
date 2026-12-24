example_dir <- function() system.file("extdata", package = "pointcoral")

quiet <- function(code) suppressMessages(suppressWarnings(code))

new_project <- function(points = TRUE) {
  p <- create_project(tempfile("project_"), name = "Test")
  if (points) quiet(add_points(p, example_dir())) else quiet(add_photos(p, example_dir()))
}
