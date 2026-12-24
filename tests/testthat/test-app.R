test_that("the page builds and has every tab", {
  ui <- as.character(pointcoralstudio:::pc_app_ui())
  for (tab in c("Start", "Import", "Labels", "Points", "Check", "Photos", "Results")) expect_match(ui, paste0("data-value=\"", tab, "\""))
  expect_true(file.exists(system.file("app", "editor.js", package = "pointcoralstudio")))
})

test_that("actions in the app are saved to the project", {
  p <- new_project()
  id <- "H_211_E_U-1"
  saved <- function() open_project(p$path)
  one <- function(k) {
    q <- saved()$points
    q[q$image_id == id & q$point_id == k, ]
  }
  shiny::testServer(pointcoralstudio:::pc_app_server(p$path), {
    session$setInputs(photo_filter = "all", pc_selected = list(1L), mode = "select", reason = "")
    session$setInputs(pick_photo = list(value = id))
    expect_equal(rv$photo, id)

    session$setInputs(pc_event = list(type = "label", photo = id, points = list(1L, 2L), label = "SPO"))
    expect_equal(one(2)$label, "SPO")

    # A move is saved at once, with the reason if there is one.
    x <- one(1)$x_px
    session$setInputs(pc_event = list(type = "move", photo = id, points = list(1L), dx = 5L, dy = 0L))
    expect_equal(one(1)$x_px, x + 5L)
    session$setInputs(reason = "Cropped", pc_event = list(type = "shift", photo = id, dx = -1L, dy = 0L))
    expect_equal(one(1)$x_px, x + 4L)
    session$setInputs(undo = 1)
    expect_equal(one(1)$x_px, x + 5L)
    # It only waits for one when the user asked to be asked.
    session$setInputs(reason = "", opt_reason = FALSE)
    session$setInputs(opt_reason = TRUE)
    session$setInputs(pc_event = list(type = "move", photo = id, points = list(1L), dx = 5L, dy = 0L, n = 2))
    expect_equal(one(1)$x_px, x + 5L)
    session$setInputs(ask_reason = "Cropped", move_yes = 1)
    expect_equal(one(1)$x_px, x + 10L)

    # Outlines: draw, change, scale, and undo each step.
    shape <- function(...) session$setInputs(pc_event = list(type = "shape", photo = id, id = 1L, kind = "area", n = stats::runif(1), ...))
    now <- function() saved()$measurements
    shape(x = list(0, 100, 100, 0), y = list(0, 0, 50, 50), name = "", label = "")
    expect_equal(now()$size_px, 5000)
    expect_true(is.na(now()$value))
    shape(x = list(0, 200, 200, 0, 0), y = list(0, 0, 50, 50, 25), name = "Colony", label = "SPO")
    expect_equal(nrow(now()), 1L)
    expect_equal(now()[c("size_px", "name", "label")], tibble::tibble(size_px = 10000, name = "Colony", label = "SPO"))
    session$setInputs(pc_event = list(type = "scale", photo = id, all = FALSE, cm = 10, x = list(0, 100), y = list(0, 0)))
    expect_equal(now()$value, 100)
    session$setInputs(undo = 2)
    expect_true(is.na(now()$value))
    # A scale with a name on it would reach the browser as something else.
    expect_null(names(proj()$photos$px_per_cm))
    session$setInputs(undo = 3)
    expect_equal(now()$size_px, 5000)
    session$setInputs(pc_event = list(type = "shape_drop", photo = id, id = 1L))
    expect_equal(nrow(now()), 0L)
    session$setInputs(undo = 4)
    expect_equal(now()$size_px, 5000)

    session$setInputs(photo_done = FALSE)
    session$setInputs(photo_done = TRUE)
    expect_true(saved()$photos$reviewed[saved()$photos$image_id == id])

    session$setInputs(grouping = "group", label_ticks = list("S", "P"), group_name = "Sediment", group_apply = 1)
    expect_equal(saved()$labels$group[saved()$labels$label %in% c("P", "S")], c("Sediment", "Sediment"))
    session$setInputs(label_edit = list(label = "S", field = "name", value = "Fine sand"))
    expect_equal(saved()$labels$name[saved()$labels$label == "S"], "Fine sand")
  })
  h <- open_project(p$path)$history
  expect_setequal(unique(h$action), c("relabel", "move", "shift"))
  expect_setequal(stats::na.omit(unique(h$reason[h$action != "relabel"])), c("No reason given", "Cropped"))
  expect_length(list_backups(p), 1L)
})

test_that("a table from another program is imported with its column match", {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(File = "HIW_158_W_U-1.jpg", PosX = c(10, 20), PosY = c(5, 6), Taxon = c("Sponge", "NA")), f, row.names = FALSE)
  p <- create_project(tempfile("other_"))
  shiny::testServer(pointcoralstudio:::pc_app_server(p$path), {
    session$setInputs(point_path = f, look = 1)
    expect_equal(rv$looked$format, "table")
    session$setInputs(
      col_photo = "file", col_x = "pos_x", col_y = "pos_y", col_label = "taxon", col_point = "", col_note = "",
      units = "pixel", first_pixel = "0", point_photos = example_dir(), import = 1
    )
  })
  q <- open_project(p$path)
  expect_equal(q$points$x_px, c(10L, 20L))
  expect_equal(q$points$label, c("Sponge", "NA"))
  expect_equal(pointcoralstudio:::pc_saved_columns(q, c("file", "pos_x", "pos_y", "taxon"))$x, "pos_x")
})

test_that("site and transect come from names and folders", {
  ph <- data.frame(image_id = c("H_211_E_U-1", "OB-2"), original_path = c("/data/46-47 meters/Pico/a.jpg", "/data/60 m/Weinberg/b.jpg"), image_path = NA)
  x <- pointcoralstudio:::pc_info_from_names(ph, site = "folder", transect = c("part 2", "part 3"), depth = "folder above")
  expect_equal(x$site, c("Pico", "Weinberg"))
  expect_equal(x$transect, c("211_E", "2"))
  expect_equal(x$depth_m, c(46, 60))
})

test_that("dates in folder names are understood", {
  d <- pointcoralstudio:::pc_parse_date(c("02_Sep_2009", "03_Dic_2009", "survey 2010-03-04", "20090902", "Pico", NA))
  expect_equal(d, as.Date(c("2009-09-02", "2009-12-03", "2010-03-04", "2009-09-02", NA, NA)))
})

test_that("codes with quotes and brackets cannot break the page", {
  p <- relabel_points(new_project(), "H_211_E_U-1", 1, "a\"<b>&")
  for (h in list(pointcoralstudio:::pc_label_buttons(p), as.character(pointcoralstudio:::pc_label_table(p)))) {
    expect_no_match(h, "a\"<b>", fixed = TRUE)
    expect_match(h, "a&quot;&lt;b&gt;&amp;", fixed = TRUE)
  }
})

test_that("rotation tags are read from JPEG files", {
  f <- file.path(example_dir(), "H_211_E_U-1.jpg")
  expect_equal(pointcoralstudio:::pc_jpeg_rotation(f), 1L)
  b <- readBin(f, "raw", file.size(f))
  exif <- as.raw(c(
    0xFF, 0xE1, 0x00, 0x22, 0x45, 0x78, 0x69, 0x66, 0, 0, 0x49, 0x49, 0x2A, 0, 8, 0, 0, 0,
    1, 0, 0x12, 0x01, 3, 0, 1, 0, 0, 0, 6, 0, 0, 0, 0, 0, 0, 0
  ))
  g <- tempfile(fileext = ".jpg")
  writeBin(c(b[1:2], exif, b[-(1:2)]), g)
  expect_equal(pointcoralstudio:::pc_jpeg_rotation(g), 6L)
})
