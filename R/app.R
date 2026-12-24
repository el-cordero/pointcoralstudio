#' Open pointcoralstudio
#'
#' Opens a window where you can do everything with the mouse: import points and
#' photos, label points, move them, outline colonies, check your work, build
#' transect strips, and write results. It runs on your own computer and works
#' without internet.
#'
#' Every change is saved to the project folder as you make it. A backup is made
#' each time a project is opened. The folder is an ordinary
#' [pointcoral project][pointcoral::create_project], so you can go on with it in
#' a script at any time.
#'
#' In RStudio you can also choose *Open pointcoralstudio* from the Addins menu.
#'
#' @param path Project folder to open. Leave it out to choose or create one in
#'   the window.
#' @param ... Passed to [shiny::runApp()], for example `port`.
#'
#' @return The app object, invisibly. It is called for the window it opens.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   open_studio()
#' }
open_studio <- function(path = NULL, ...) {
  app <- pc_app(path)
  if (interactive()) {
    dots <- list(...)
    if (is.null(dots$launch.browser)) dots$launch.browser <- TRUE
    do.call(shiny::runApp, c(list(app), dots))
  }
  invisible(app)
}

pc_app <- function(path = NULL) {
  shiny::addResourcePath("pointcoralstudio", system.file("app", package = "pointcoralstudio"))
  shiny::addResourcePath("pointcoralstudio-sample", system.file("extdata", package = "pointcoral"))
  if (!is.null(path)) path <- open_project(path)$path
  shiny::shinyApp(pc_app_ui(), pc_app_server(path))
}

# User interface --------------------------------------------------------------

pc_app_ui <- function() {
  t <- shiny::tags
  # Changes with every install, so that the browser never uses an older copy.
  version <- as.integer(max(file.mtime(list.files(system.file("app", package = "pointcoralstudio"), full.names = TRUE))))
  shiny::bootstrapPage(
    title = "pointcoralstudio",
    t$head(
      t$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      t$link(rel = "icon", type = "image/svg+xml", href = "pointcoralstudio/icon.svg"),
      t$link(rel = "stylesheet", href = paste0("pointcoralstudio/app.css?v=", version))
    ),
    t$div(
      class = "pc-bar",
      t$div(class = "pc-name", shiny::textOutput("project_name", inline = TRUE)),
      t$div(
        class = "pc-right",
        shiny::textOutput("saved", inline = TRUE),
        shiny::actionButton("quit", "Quit", class = "pc-quit")
      )
    ),
    shiny::tabsetPanel(
      id = "tab",
      shiny::tabPanel("Start", pc_ui_start()),
      shiny::tabPanel("Import", pc_ui_import()),
      shiny::tabPanel("Labels", pc_ui_labels()),
      shiny::tabPanel("Points", pc_ui_points()),
      shiny::tabPanel("Check", pc_ui_check()),
      shiny::tabPanel("Photos", pc_ui_photos()),
      shiny::tabPanel("Results", pc_ui_results())
    ),
    # Sharpening for the photo view.
    shiny::HTML(paste0(
      "<svg width=\"0\" height=\"0\" style=\"position:absolute\"><filter id=\"pc-sharp\">",
      "<feConvolveMatrix order=\"3\" kernelMatrix=\"0 -0.6 0 -0.6 3.4 -0.6 0 -0.6 0\" preserveAlpha=\"true\"/></filter></svg>"
    )),
    t$script(src = paste0("pointcoralstudio/editor.js?v=", version))
  )
}

# Line icons, 20 by 20.
pc_icon <- function(name) {
  d <- c(
    select = "M5 3l10 6.2-4.4 1L8.4 14.6z",
    move = "M10 2.5v15M2.5 10h15M7.8 4.7L10 2.5l2.2 2.2M7.8 15.3l2.2 2.2 2.2-2.2M4.7 7.8L2.5 10l2.2 2.2M15.3 7.8l2.2 2.2-2.2 2.2",
    shift = "M3.5 6.5h9M10 4l2.5 2.5L10 9M7.5 13.5h9M14 11l2.5 2.5L14 16",
    scale = "M2.5 7h15v6h-15zM5.5 7v2.5M8.5 7v3.5M11.5 7v2.5M14.5 7v3.5",
    length = "M4.5 15.5l4-7 3.5 3.5 4-7.5M4.5 15.5h.01M8.5 8.5h.01M12 12h.01M16 4.5h.01",
    area = "M4 7.5L10.5 3.5 16.5 8 14 16 6 15z",
    undo = "M7 4L3.5 7.5 7 11M3.5 7.5h8a5 5 0 0 1 0 10H8",
    minus = "M5 10h10", plus = "M10 5v10M5 10h10",
    fit = "M3.5 7.5v-4h4M12.5 3.5h4v4M16.5 12.5v4h-4M7.5 16.5h-4v-4"
  )[[name]]
  shiny::HTML(paste0(
    "<svg class=\"pc-i\" viewBox=\"0 0 20 20\" aria-hidden=\"true\"><path d=\"", d, "\"/></svg>"
  ))
}

# One section of a page: what it is on the left, the controls on the right.
pc_card <- function(title, ..., about = NULL, wide = FALSE) {
  shiny::tags$section(
    class = if (wide) "pc-card pc-wide" else "pc-card",
    shiny::div(class = "pc-about", shiny::h3(title), if (!is.null(about)) shiny::p(about)),
    shiny::div(class = "pc-do", ...)
  )
}

pc_page <- function(...) shiny::div(class = "pc-page", ...)

pc_row <- function(...) shiny::div(class = "pc-row", ...)

pc_muted <- function(...) shiny::p(class = "pc-muted", ...)

# Progress drawn as a transect tape.
pc_tape <- function(percent, text, id = NULL) {
  shiny::div(
    class = "pc-progress",
    shiny::div(class = "pc-tape", id = id, style = sprintf("--done:%.1f%%", percent)),
    shiny::span(id = if (!is.null(id)) paste0(id, "_text"), text)
  )
}

# A path box with a Browse button that opens the folder window.
pc_path_input <- function(id, label, kind = c("folder", "file", "either"), width = "440px") {
  kind <- match.arg(kind)
  pc_row(
    shiny::textInput(id, label, width = width),
    shiny::tags$button(
      type = "button", class = "btn btn-default", `data-pc` = "browse",
      `data-value` = paste(id, kind), "Browse"
    )
  )
}

pc_ui_start <- function() {
  t <- shiny::tags
  shiny::tagList(
    shiny::conditionalPanel(
      "!output.has_project",
      t$div(
        class = "pc-welcome",
        t$div(class = "pc-cover", role = "img", `aria-label` = "A photoquadrat with points on it", pc_cover_points()),
        t$div(
          class = "pc-open",
          t$h1("pointcoralstudio"),
          t$p(class = "pc-lead", "Label photoquadrats, check the points, and get percent cover."),
          shiny::uiOutput("recent"),
          t$h2("Open a project"),
          pc_path_input("open_path", "Project folder", width = "320px"),
          shiny::actionButton("open", "Open project", class = "btn-primary"),
          t$h2("Start a new project"),
          shiny::textInput("new_name", "Name", placeholder = "Weinberg 2026", width = "320px"),
          pc_path_input("new_where", "Put its folder in", width = "320px"),
          shiny::actionButton("create", "Create project", class = "btn-primary"),
          t$p(class = "pc-sample", "New here? ", shiny::actionLink("sample", "Try it with two sample photos"))
        )
      )
    ),
    shiny::conditionalPanel(
      "output.has_project",
      pc_page(
        shiny::uiOutput("overview"),
        pc_card("Steps", shiny::uiOutput("steps")),
        pc_card(
          "Project folder",
          about = "Everything is saved here as you work.",
          shiny::uiOutput("project_path"),
          pc_row(
            shiny::actionButton("open_folder", "Open folder"),
            shiny::actionButton("close", "Close project")
          )
        ),
        pc_card(
          "Backups",
          about = "One is made each time you open the project. The newest 20 are kept.",
          pc_row(
            shiny::selectInput("which_backup", NULL, choices = character(), width = "260px"),
            shiny::actionButton("restore", "Go back to this one"),
            shiny::actionButton("backup", "Back up now")
          )
        )
      )
    )
  )
}

# The points of the sample photo, drawn over it on the first page.
pc_cover_points <- function() {
  x <- c(70, 172, 268, 391, 455, 548, 640, 742, 838, 118, 232, 340, 470, 590, 700, 812, 88, 205, 322, 430, 560, 668, 790)
  y <- c(82, 60, 128, 70, 150, 96, 172, 88, 140, 210, 262, 232, 300, 250, 318, 268, 372, 420, 390, 452, 402, 470, 410)
  col <- rep_len(c("#E4572E", "#F3C13A", "#3BA55D", "#2E86AB", "#FF8FA3"), length(x))
  shiny::HTML(paste0(
    "<svg viewBox=\"0 0 900 573\" preserveAspectRatio=\"xMidYMid slice\">",
    "<image href=\"pointcoralstudio-sample/H_211_E_U-1.jpg\" width=\"900\" height=\"573\"/>",
    paste0("<circle cx=\"", x, "\" cy=\"", y, "\" r=\"6\" stroke=\"#0c1a1f\" stroke-width=\"4.5\"/><circle cx=\"", x, "\" cy=\"", y, "\" r=\"6\" stroke=\"", col, "\" stroke-width=\"2.5\"/>", collapse = ""),
    "</svg>"
  ))
}

pc_ui_import <- function() {
  pc_page(
    pc_card(
      "Photos",
      about = "Choose the folder that holds them. Folders inside it are searched too.",
      pc_path_input("photo_path", "Folder"),
      shiny::checkboxInput("photo_copy", "Copy the photos into the project (uses more disk space)", FALSE, width = "100%"),
      shiny::actionButton("add_photos", "Add photos", class = "btn-primary")
    ),
    pc_card(
      "Points from another program",
      about = "CPCe and CoralNet files are recognized. For any other program, export a table with one row per point.",
      pc_path_input("point_path", "File or folder", "either"),
      pc_path_input("point_photos", "Folder with their photos, if it is somewhere else"),
      shiny::actionButton("look", "Check files"),
      shiny::uiOutput("point_setup")
    ),
    pc_card(
      "New points",
      about = "Places points on every photo that has none, ready to label.",
      pc_row(
        shiny::selectInput("layout", "Layout", c(
          "Random" = "random", "Random in each grid cell" = "stratified",
          "Even grid" = "grid", "Square grid" = "square"
        ), width = "210px"),
        shiny::conditionalPanel("input.layout == 'random' || input.layout == 'stratified'", shiny::numericInput("n_points", "Points per photo or cell", 50, 1, 2000, width = "180px")),
        shiny::conditionalPanel("input.layout != 'random'", shiny::numericInput("n_cols", "Columns", 10, 1, 100, width = "90px")),
        shiny::conditionalPanel("input.layout == 'stratified' || input.layout == 'grid'", shiny::numericInput("n_rows", "Rows", 5, 1, 100, width = "90px")),
        shiny::numericInput("margin", "Empty edge (%)", 0, 0, 45, width = "120px")
      ),
      shiny::actionButton("place", "Place points", class = "btn-primary")
    ),
    pc_card(
      "Site, transect, depth, and date",
      about = "Pick the parts of the photo name or folder that hold each one.",
      shiny::uiOutput("name_parts")
    ),
    pc_card(
      "Type them instead",
      about = "For photos whose names do not say. Leave a box empty to keep what is there.",
      shiny::selectInput("info_set", "A whole site, transect, or folder", c("Choose photos one by one" = ""), width = "360px"),
      shiny::selectizeInput("info_photos", "Photos", choices = NULL, multiple = TRUE, width = "100%"),
      pc_row(
        shiny::textInput("info_site", "Site", width = "170px"),
        shiny::textInput("info_transect", "Transect", width = "170px"),
        shiny::textInput("info_depth", "Depth (m)", width = "100px"),
        shiny::textInput("info_date", "Date", placeholder = "2026-12-31", width = "120px")
      ),
      shiny::actionButton("info_save", "Save")
    ),
    pc_card(
      "Read them from a table",
      about = "One row per photo, with a column named image_file and columns for site, transect, depth_m, or anything else.",
      pc_path_input("info_path", "Table", "file"),
      shiny::actionButton("info_table", "Read table")
    )
  )
}

pc_ui_labels <- function() {
  pc_page(
    pc_card(
      "Label list",
      about = "Reads a CPCe code file, or a table with a code column and optional name and category columns.",
      pc_path_input("label_path", "File", "file"),
      shiny::actionButton("read_labels", "Read list", class = "btn-primary")
    ),
    pc_card(
      "Add one label",
      pc_row(
        shiny::textInput("new_label", "Code", width = "120px"),
        shiny::textInput("new_label_name", "Full name", width = "240px"),
        shiny::actionButton("add_label", "Add")
      )
    ),
    pc_card(
      "Groups",
      about = "The categories used in the results. A label stays separate until you group it. You can keep several sets, such as a detailed one and a simple one.",
      pc_row(
        shiny::selectInput("grouping", "Set of groups", c("Main" = "group"), width = "190px"),
        shiny::textInput("new_grouping", "New set", placeholder = "Name", width = "160px"),
        shiny::actionButton("add_grouping", "Add set")
      ),
      pc_row(
        shiny::textInput("group_name", "Put ticked labels in", placeholder = "Calcareous algae", width = "220px"),
        shiny::actionButton("group_apply", "Group"),
        shiny::actionButton("group_split", "Separate them")
      )
    ),
    pc_card(
      "Labels",
      wide = TRUE,
      pc_row(
        shiny::checkboxInput("labels_used", "Only show labels that are in use", FALSE),
        shiny::actionButton("labels_ok", "Names and groups are right", class = "btn-primary")
      ),
      shiny::uiOutput("label_table")
    )
  )
}

pc_ui_points <- function() {
  t <- shiny::tags
  tool <- function(icon, text, key) t$span(class = "pc-tool", title = paste0(text, " (", key, ")"), pc_icon(icon), t$small(text))
  button <- function(do, icon, text) t$button(type = "button", `data-do` = do, title = text, `aria-label` = text, pc_icon(icon))
  t$div(
    class = "pc-work",
    # Photos
    t$div(
      class = "pc-left",
      shiny::selectInput("photo_filter", NULL, c("All photos" = "all"), width = "100%"),
      t$div(id = "photo_list", class = "pc-photos"),
      t$div(
        class = "pc-foot",
        pc_tape(0, "", id = "pc_tape"),
        shiny::checkboxInput("photo_done", "Reviewed", FALSE),
        pc_row(
          shiny::actionButton("prev_photo", "Previous", title = "Previous photo (P)"),
          shiny::actionButton("next_photo", "Next", title = "Next photo (N)")
        )
      )
    ),
    # The photo, with its tools on top of it
    t$div(
      id = "pc_editor", tabindex = "0", `data-mode` = "select",
      t$canvas(class = "pc-photo"), t$canvas(class = "pc-top"),
      t$div(class = "pc-msg l", "Opening photo"),
      t$div(
        class = "pc-msg m", shiny::textOutput("no_photo"),
        shiny::conditionalPanel("output.has_photos", t$button(type = "button", class = "btn btn-default", `data-pc` = "browse", `data-value` = "link_path file", "Find this photo"))
      ),
      t$div(
        class = "pc-float pc-rail",
        shiny::radioButtons("mode", NULL,
          choiceNames = list(
            tool("select", "Select", "V"), tool("move", "Move", "M"), tool("shift", "Shift all", "S"),
            tool("scale", "Scale", "C"), tool("length", "Length", "L"), tool("area", "Area", "A")
          ),
          choiceValues = c("select", "move", "shift", "scale", "length", "area")
        ),
        shiny::actionButton("undo", shiny::tagList(pc_icon("undo"), t$small("Undo")), title = "Undo (Ctrl or Cmd Z)")
      ),
      t$div(
        class = "pc-float pc-show",
        shiny::radioButtons("show_points", NULL, c("All points" = "all", "Selected" = "one", "None" = "none"), inline = TRUE)
      ),
      t$div(
        class = "pc-float pc-reason",
        shiny::textInput("reason", NULL, placeholder = "Reason for moving (optional)", width = "300px")
      ),
      t$div(
        class = "pc-float pc-scale", id = "scale_card", hidden = NA,
        t$label(`for` = "scale_cm", "Length of this line"),
        t$div(class = "pc-row", t$input(id = "scale_cm", class = "form-control", type = "text", inputmode = "decimal", autocomplete = "off"), t$span("cm")),
        t$label(class = "pc-check", t$input(type = "checkbox", id = "scale_all"), t$span(id = "scale_all_text")),
        t$div(
          class = "pc-row", t$button(type = "button", class = "btn btn-primary", `data-do` = "scale_save", "Save scale"),
          t$button(type = "button", class = "btn btn-default", `data-do` = "scale_cancel", "Cancel")
        )
      ),
      t$div(
        class = "pc-hint", shiny::textOutput("mode_help", inline = TRUE),
        t$span(class = "pc-tip", "Drag a corner to move it. Click an edge to add one, right-click to remove one. Shift selects several.")
      ),
      t$div(
        class = "pc-float pc-zoom",
        t$button(type = "button", id = "pc_scale_now", `data-do` = "scale_mode", title = "Set the scale (C)"),
        button("zoom_out", "minus", "Zoom out"), t$span(id = "pc_zoom_now", "100%"), button("zoom_in", "plus", "Zoom in"), button("zoom_fit", "fit", "Fit the photo (0)")
      )
    ),
    # What is selected, and the labels
    t$div(
      class = "pc-side",
      t$div(
        id = "shape_card", class = "pc-info", hidden = NA,
        t$h3(t$span(id = "shape_title"), t$span(id = "shape_size", class = "pc-size")),
        pc_muted(id = "shape_label"),
        t$input(id = "shape_name", class = "form-control", type = "text", placeholder = "Name, such as Colony 1 (optional)", autocomplete = "off"),
        t$p(class = "pc-muted", id = "shape_meta"),
        pc_row(
          t$button(type = "button", class = "btn btn-default", `data-do` = "shape_done", "Done"),
          t$button(type = "button", class = "btn btn-default pc-drop", `data-do` = "shape_drop", "Delete")
        )
      ),
      t$div(id = "point_card", class = "pc-info", shiny::uiOutput("point_info")),
      t$input(id = "pc_find_label", class = "form-control", type = "text", placeholder = "Find a label ( / )", `aria-label` = "Find a label", autocomplete = "off"),
      shiny::uiOutput("label_list"),
      t$details(
        open = NA, t$summary("Outlines and lengths"),
        t$div(id = "shape_list", class = "pc-shapes"),
        shiny::checkboxInput("show_shapes", "Show them on the photo", TRUE)
      ),
      t$details(
        t$summary("View"),
        shiny::selectInput("point_filter", "Points to show", c("Every point" = "all", "Without a label" = "open", "Flagged" = "flagged"), width = "100%"),
        shiny::checkboxInput("show_text", "Show numbers and labels", TRUE),
        shiny::sliderInput("bright", "Brightness", 40, 260, 100, 5, ticks = FALSE),
        shiny::sliderInput("contrast", "Contrast", 40, 260, 100, 5, ticks = FALSE),
        shiny::sliderInput("saturate", "Color", 0, 300, 100, 5, ticks = FALSE),
        shiny::checkboxInput("sharp", "Sharper", FALSE),
        shiny::checkboxInput("corrected", "Correct underwater color", FALSE),
        shiny::actionButton("view_reset", "Reset view", class = "btn-sm")
      ),
      t$details(
        t$summary("Options"),
        shiny::checkboxInput("pc_next", "Go to the next point after labeling", TRUE),
        shiny::checkboxInput("pc_follow", "Keep the point in the middle when zoomed in", TRUE),
        shiny::checkboxInput("opt_name", "Ask for a name after drawing", FALSE),
        shiny::checkboxInput("opt_reason", "Ask why when I move points", FALSE)
      ),
      t$details(t$summary("Keys"), shiny::HTML(pc_keys()))
    )
  )
}

pc_keys <- function() {
  k <- c(
    "1 to 9" = "Use one of the first nine labels", "/" = "Find a label", "\u2190 \u2192" = "Previous or next point",
    "N, P" = "Next or previous photo", "V M S" = "Select, move, shift all", "C L A" = "Scale, length, area",
    "Enter" = "Finish an outline", "Delete" = "Remove corners, or the outline", "Shift" = "Add to the selection, or drag a box",
    "Ctrl A" = "Select every corner or point", "Arrows" = "Move what is selected, 10 pixels with Shift",
    "F" = "Flag the point", "H" = "Hide points", "0 + \u2212" = "Fit, zoom in, zoom out", "Ctrl Z" = "Undo", "Esc" = "Let go"
  )
  paste0("<dl class=\"pc-keys\">", paste0("<dt>", names(k), "</dt><dd>", k, "</dd>", collapse = ""), "</dl>")
}

pc_ui_check <- function() {
  pc_page(
    pc_card("To look at", about = "Things that may need fixing before you use the results.", shiny::uiOutput("issues")),
    pc_card(
      "Look through one label",
      wide = TRUE,
      about = "Shows what is under the points with the same label, so odd ones stand out. Click a picture to go to the point.",
      pc_row(
        shiny::selectInput("gallery_label", "Label", choices = character(), width = "260px"),
        shiny::numericInput("gallery_n", "How many", 24, 6, 96, 6, width = "100px"),
        shiny::actionButton("gallery", "Show", class = "btn-primary")
      ),
      shiny::uiOutput("gallery_view")
    ),
    pc_card(
      "Photo quality",
      about = "Finds photos that are dark, blurry, damaged, or look like another photo.",
      shiny::actionButton("check_photos", "Check photos"),
      shiny::uiOutput("photo_check")
    ),
    pc_card(
      "Overlays",
      about = "Saves a copy of each photo with its points and outlines drawn on it.",
      shiny::actionButton("overlays", "Write overlays")
    ),
    pc_card("Notes on points", about = "Notes such as disease codes, and the label under each. Check that the two make sense together.", shiny::uiOutput("notes_view")),
    pc_card("Edit history", wide = TRUE, about = "The newest 200 changes. The full list is in 4_quality_check/edit_history.csv.", shiny::uiOutput("history"))
  )
}

pc_ui_photos <- function() {
  t <- shiny::tags
  pc_page(
    pc_card(
      "Photos to use",
      about = "For the strip, the contact sheet, and color.",
      pc_row(
        shiny::selectInput("comp_from", "From", choices = c("All photos" = "all"), width = "300px"),
        shiny::textInput("comp_name", "Name for the files", "Transect", width = "200px")
      ),
      shiny::textOutput("comp_count")
    ),
    pc_card(
      "Transect strip",
      wide = TRUE,
      about = "Lays the photos side by side in order. Find overlap lines up neighbors where it is sure. Drag photos to fix the rest, or use the arrow keys.",
      pc_row(
        shiny::actionButton("strip_make", "Lay out photos", class = "btn-primary"),
        shiny::actionButton("strip_match", "Lay out and find overlap"),
        shiny::uiOutput("strip_saved", inline = TRUE)
      ),
      t$div(id = "pc_strip", tabindex = "0"),
      t$div(class = "checkbox", t$label(
        t$input(type = "checkbox", id = "strip_rest", checked = NA),
        t$span("Move the photos after it too")
      )),
      shiny::textOutput("strip_info"),
      pc_row(
        shiny::numericInput("strip_height", "Height of the saved image (pixels)", 600, 100, 4000, 100, width = "240px"),
        shiny::checkboxInput("strip_points", "Draw points", TRUE),
        shiny::actionButton("strip_draw", "Save strip image")
      )
    ),
    pc_card(
      "Contact sheet",
      about = "All photos on one page.",
      pc_row(
        shiny::numericInput("sheet_cols", "Photos per row", 5, 1, 20, width = "130px"),
        shiny::checkboxInput("sheet_points", "Draw points", TRUE),
        shiny::actionButton("sheet", "Save contact sheet")
      )
    ),
    pc_card(
      "Color-corrected copies",
      about = "Reduces the blue and green cast. Your photos do not change, and points still line up.",
      pc_row(
        shiny::sliderInput("cc_strength", "Strength (%)", 0, 100, 100, 5, ticks = FALSE, width = "240px"),
        shiny::actionButton("cc", "Save corrected copies")
      )
    ),
    pc_card(
      "Cut a transect image into quadrats",
      about = "For a photo mosaic or any other long image. Empty background is trimmed and skipped.",
      pc_path_input("cut_path", "Long image", "file"),
      shiny::radioButtons("cut_by", NULL, c("Number of quadrats" = "n", "Quadrat width (cm)" = "cm", "Quadrat width (pixels)" = "px"), inline = TRUE),
      pc_row(
        shiny::numericInput("cut_value", "Number or width", 10, 1, width = "130px"),
        shiny::conditionalPanel("input.cut_by == 'cm'", shiny::numericInput("cut_scale", "Pixels per cm", NULL, 0, width = "120px"))
      ),
      shiny::checkboxInput("cut_add", "Add the quadrats to this project", TRUE),
      shiny::actionButton("cut", "Cut into quadrats")
    ),
    pc_card(
      "Plan quadrats for the field",
      about = "Makes a sheet to print, with the position of each quadrat on the tape.",
      pc_row(
        shiny::numericInput("plan_length", "Transect (m)", 10, 0.1, width = "110px"),
        shiny::numericInput("plan_n", "Quadrats", 10, 1, width = "95px"),
        shiny::numericInput("plan_width", "Quadrat (m)", 0.7, 0.01, step = 0.05, width = "110px"),
        shiny::numericInput("plan_transects", "Transects", 4, 1, width = "95px"),
        shiny::selectInput("plan_layout", "Placement", c("Even spacing" = "regular", "Random" = "random"), width = "150px")
      ),
      shiny::actionButton("plan", "Make field sheet")
    )
  )
}

pc_ui_results <- function() {
  pc_page(
    pc_card(
      "Cover",
      wide = TRUE,
      pc_row(
        shiny::selectInput("res_grouping", "Set of groups", c("Main" = "group"), width = "190px"),
        shiny::actionButton("results", "Calculate and save", class = "btn-primary"),
        shiny::actionButton("report", "Report"),
        shiny::actionButton("report_word", "Report for Word"),
        shiny::uiOutput("result_files", inline = TRUE)
      ),
      shiny::uiOutput("result_view")
    ),
    pc_card(
      "Files for other programs",
      about = "Saved in 7_exports.",
      pc_row(
        shiny::actionButton("exp_table", "Plain table"),
        shiny::actionButton("exp_coralnet", "CoralNet"),
        shiny::actionButton("exp_training", "Image model training")
      )
    ),
    pc_card(
      "How many photos and points are enough",
      about = "Uses the points you have to estimate how precise a survey of a given size would be.",
      pc_row(
        shiny::selectInput("plan_class", "Group", choices = character(), width = "240px"),
        shiny::textInput("plan_photos", "Photos per site", "10, 20, 40, 80", width = "150px"),
        shiny::textInput("plan_points", "Points per photo", "25, 50, 100", width = "150px"),
        shiny::actionButton("plan_go", "Estimate")
      ),
      shiny::uiOutput("plan_view")
    )
  )
}
