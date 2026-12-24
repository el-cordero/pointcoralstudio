# Server for the app. The app holds no logic of its own about points:
# each action calls the same exported function a script would use, so anything
# done here can be repeated in R and is recorded the same way.

pc_app_server <- function(path = NULL) {
  sessions <- 0L
  function(input, output, session) {
    # Stop R when the last window is closed, but not when the page is reloaded.
    sessions <<- sessions + 1L
    session$onSessionEnded(function() {
      sessions <<- sessions - 1L
      if (interactive() && requireNamespace("later", quietly = TRUE)) {
        later::later(function() if (sessions == 0L) shiny::stopApp(), 5)
      }
    })

    rv <- shiny::reactiveValues(
      project = NULL, saved = NULL, photo = NULL, redraw = 0, labels_v = 0,
      looked = NULL, strip = NULL, strip_name = NULL, reason = "", pending = NULL,
      browse = NULL, gallery = NULL, photo_check = NULL, plan = NULL, results_v = 0
    )
    store <- pc_photo_store(session)
    # What was changed in this window, in order, so that Undo takes back points
    # and outlines alike.
    trail <- list()

    # Runs an action and shows its messages, warnings, and errors in the app.
    # Messages with the same id replace each other.
    say <- function(text, type = "message", time = 6, id = NULL) {
      shiny::showNotification(gsub("\n| \\(`[^)]*`\\)", " ", cli::ansi_strip(text)), type = type, duration = time, id = id)
    }
    run <- function(code, done = NULL, wait = NULL) {
      out <- tryCatch(
        withCallingHandlers(
          if (is.null(wait)) code else shiny::withProgress(code, message = wait, value = 0.6),
          warning = function(w) {
            say(conditionMessage(w), "warning", 12)
            invokeRestart("muffleWarning")
          },
          message = function(m) {
            say(conditionMessage(m))
            invokeRestart("muffleMessage")
          }
        ),
        error = function(e) {
          say(conditionMessage(e), "error", 15)
          NULL
        }
      )
      if (!is.null(out) && !is.null(done)) say(done)
      out
    }
    # Long jobs run one photo at a time so that the bar can move.
    one_by_one <- function(items, text, fn) {
      shiny::withProgress(message = text, value = 0, {
        out <- lapply(seq_along(items), function(i) {
          shiny::setProgress(i / length(items), detail = paste(i, "of", length(items)))
          fn(items[[i]])
        })
        unlist(out)
      })
    }
    change <- function(code, done = NULL, wait = NULL) {
      old <- shiny::isolate(rv$project)
      p <- run(code, done, wait)
      if (is.null(p)) {
        return(FALSE)
      }
      if (!is.null(old) && nrow(p$history) > nrow(old$history)) trail[[length(trail) + 1L]] <<- list(kind = "points")
      rv$project <- p
      rv$saved <- Sys.time()
      TRUE
    }
    proj <- function() {
      shiny::req(rv$project)
      rv$project
    }
    clean_path <- function(x) path.expand(trimws(gsub("^['\"]|['\"]$", "", trimws(x %||% ""))))
    need <- function(x, text) {
      if (length(x) == 0L || !nzchar(x[1])) {
        say(text, "warning")
        shiny::req(FALSE)
      }
      x
    }

    # Opening and closing -------------------------------------------------------
    show_project <- function(p) {
      backup_project(p)
      pc_remember_project(p)
      rv$project <- p
      rv$saved <- Sys.time()
      rv$labels_v <- rv$labels_v + 1
      rv$strip <- NULL
      rv$gallery <- rv$photo_check <- rv$plan <- NULL
      rv$results <- pc_last_results(p)
      rv$results_v <- rv$results_v + 1
      trail <<- list()
      for (i in c("opt_name", "opt_reason")) shiny::updateCheckboxInput(session, i, value = "yes" %in% p$settings[names(p$settings) == i])
      # Start with the first photo that still has work to do.
      open <- p$photos$image_id[p$photos$image_id %in% p$points$image_id[is.na(p$points$label)]]
      rv$photo <- if (nrow(p$photos) > 0L) c(open, p$photos$image_id)[1]
    }
    if (!is.null(path)) shiny::isolate(run(show_project(open_project(path))))

    output$has_project <- shiny::reactive(!is.null(rv$project))
    shiny::outputOptions(output, "has_project", suspendWhenHidden = FALSE)
    output$has_photos <- shiny::reactive(!is.null(rv$photo))
    shiny::outputOptions(output, "has_photos", suspendWhenHidden = FALSE)
    output$project_name <- shiny::renderText(if (is.null(rv$project)) "pointcoralstudio" else rv$project$settings[["name"]])
    shiny::observe(session$sendCustomMessage("pc_state", list(project = !is.null(rv$project))))
    output$project_path <- shiny::renderUI(shiny::p(shiny::code(rv$project$path)))
    output$saved <- shiny::renderText({
      if (is.null(rv$saved)) "" else paste("Saved", format(rv$saved, "%H:%M:%S"))
    })
    output$recent <- shiny::renderUI({
      rv$project
      r <- pc_recent_projects()
      if (nrow(r) == 0L) {
        return(NULL)
      }
      shiny::div(class = "pc-recent", lapply(seq_len(nrow(r)), function(i) {
        shiny::tags$a(href = "#", `data-pc` = "open_recent", `data-value` = r$path[i], shiny::strong(r$name[i]), shiny::tags$small(r$path[i]))
      }))
    })
    shiny::observeEvent(input$sample, {
      run({
        p <- create_project(tempfile("Sample_"), name = "Sample photos")
        p <- add_points(p, system.file("extdata", package = "pointcoral"))
        p <- set_labels(p, system.file("extdata", "pointcoral_example_crosswalk.csv", package = "pointcoral"))
        show_project(p)
        say("This sample is only for trying things out. It is deleted when you close R.", time = 10)
      }, wait = "Opening the sample")
    })
    shiny::observeEvent(input$open_recent, run(show_project(open_project(input$open_recent$value))))
    shiny::observeEvent(input$open, {
      f <- need(clean_path(input$open_path), "Choose a project folder first.")
      run(show_project(open_project(f)))
    })
    shiny::observeEvent(input$create, {
      name <- need(trimws(input$new_name), "Give the project a name.")
      where <- need(clean_path(input$new_where), "Choose where to put the project.")
      run(show_project(create_project(file.path(where, gsub("[^A-Za-z0-9 ._-]+", "_", name)), name = name)))
    })
    shiny::observeEvent(input$close, {
      rv$project <- NULL
      rv$photo <- NULL
    })
    shiny::observeEvent(input$quit, {
      if (!is.null(rv$project)) save_project(rv$project, "start_page")
      shiny::showModal(shiny::modalDialog("Your work is saved. You can close this window.", footer = NULL))
      shiny::stopApp()
    })
    output$overview <- shiny::renderUI({
      p <- proj()
      s <- project_status(p)
      steps <- project_steps(p)
      i <- which(!steps$done)[1]
      n <- function(x) format(x, big.mark = ",", trim = TRUE)
      labeled <- s$points - s$unlabeled
      shiny::div(
        class = "pc-overview",
        shiny::h1(p$settings[["name"]]),
        shiny::p(class = "pc-lead", if (s$photos == 0) "Add photos to begin." else paste0(
          n(s$photos), if (s$photos == 1) " photo" else " photos", " and ", n(s$points), " points",
          if (nrow(p$measurements) > 0L) paste0(", with ", n(nrow(p$measurements)), " drawn ", if (nrow(p$measurements) == 1L) "outline or length" else "outlines and lengths") else "", "."
        )),
        if (s$points > 0) pc_tape(100 * labeled / s$points, paste(n(labeled), "of", n(s$points), "points labeled")),
        if (!is.na(i)) shiny::tags$button(type = "button", class = "btn btn-primary btn-lg", `data-pc` = "go", `data-value` = steps$tab[i], steps$step[i])
      )
    })
    output$steps <- shiny::renderUI({
      s <- project_steps(proj())
      now <- which(!s$done)[1]
      shiny::tags$ul(class = "pc-steps", lapply(seq_len(nrow(s)), function(i) {
        shiny::tags$li(
          class = if (s$done[i]) "ok" else if (i == now) "now",
          shiny::span(class = "what", shiny::tags$a(href = "#", `data-pc` = "go", `data-value` = s$tab[i], s$step[i])),
          shiny::span(class = "pc-muted", s$detail[i]),
          shiny::span(class = "st", if (s$done[i]) "Done" else if (i == now) "Next" else "To do")
        )
      }))
    })
    go <- function(tab) shiny::updateTabsetPanel(session, "tab", selected = tab)
    shiny::observeEvent(input$go, go(input$go$value))
    shiny::observeEvent(input$tab, {
      # Leaving the points tab is a good moment to bring START_HERE up to date.
      if (!is.null(rv$project) && input$tab != "Points") run(save_project(rv$project, "start_page"))
    })
    shiny::observeEvent(input$open_folder, utils::browseURL(proj()$path))
    shiny::observe({
      p <- proj()
      input$backup
      b <- list_backups(p)
      shiny::updateSelectInput(session, "which_backup", choices = stats::setNames(b, sub("_(\\d\\d)(\\d\\d)(\\d\\d)", " at \\1:\\2:\\3", b)))
    })
    shiny::observeEvent(input$backup, run(backup_project(proj()), "Backup made."), priority = 10)
    shiny::observeEvent(input$restore, {
      need(input$which_backup, "Choose a backup.")
      if (change(restore_backup(proj(), input$which_backup), "Backup restored. The points you had before are also kept as a backup.")) {
        rv$labels_v <- rv$labels_v + 1
        rv$redraw <- rv$redraw + 1
      }
    })

    # Folder window -------------------------------------------------------------
    shiny::observeEvent(input$browse, {
      v <- strsplit(input$browse$value, " ", fixed = TRUE)[[1]]
      now <- clean_path(input[[v[1]]])
      if (!nzchar(now) || !file.exists(now)) now <- shiny::isolate(rv$last_dir) %||% path.expand("~")
      if (!dir.exists(now)) now <- dirname(now)
      rv$browse <- list(target = v[1], kind = v[2], dir = pc_normalize_path(now))
      shiny::showModal(shiny::modalDialog(
        title = c(folder = "Choose a folder", file = "Choose a file", either = "Choose a folder or a file")[[v[2]]],
        shiny::uiOutput("browse_view"), size = "l", easyClose = TRUE,
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          if (v[2] != "file") shiny::actionButton("browse_use", "Use this folder", class = "btn-primary")
        )
      ))
    })
    output$browse_view <- shiny::renderUI({
      b <- shiny::req(rv$browse)
      pc_browse_view(b$dir, files = b$kind != "folder")
    })
    shiny::observeEvent(input$browse_go, rv$browse$dir <- pc_normalize_path(input$browse_go$value))
    chosen <- function(path) {
      rv$last_dir <- if (dir.exists(path)) path else dirname(path)
      if (rv$browse$target == "link_path") {
        shiny::removeModal()
        if (change(link_photo(proj(), rv$photo, path), "Photo linked.")) rv$redraw <- rv$redraw + 1
        return()
      }
      shiny::updateTextInput(session, rv$browse$target, value = path)
      shiny::removeModal()
    }
    shiny::observeEvent(input$browse_file, chosen(input$browse_file$value))
    shiny::observeEvent(input$browse_use, chosen(rv$browse$dir))

    # Import --------------------------------------------------------------------
    after_import <- function() {
      rv$labels_v <- rv$labels_v + 1
      if (is.null(rv$photo) || !rv$photo %in% rv$project$photos$image_id) rv$photo <- rv$project$photos$image_id[1]
      rv$redraw <- rv$redraw + 1
    }
    shiny::observeEvent(input$add_photos, {
      p <- proj()
      f <- need(clean_path(input$photo_path), "Choose the folder with your photos.")
      n <- nrow(p$photos)
      if (change(add_photos(p, f, copy = isTRUE(input$photo_copy)), wait = "Adding photos")) {
        say(paste(nrow(rv$project$photos) - n, "photos added."))
        after_import()
      }
    })
    shiny::observeEvent(input$look, {
      proj()
      f <- need(clean_path(input$point_path), "Choose a file or folder with points.")
      rv$looked <- run(preview_points(f), wait = "Reading files")
    })
    output$point_setup <- shiny::renderUI({
      l <- shiny::req(rv$looked)
      p <- shiny::isolate(proj())
      saved <- pc_saved_columns(p, l$columns)
      pick <- function(id, label, field, optional = FALSE) {
        ch <- l$columns
        if (optional) ch <- c("None" = "", ch)
        shiny::selectInput(paste0("col_", id), label, choices = ch, selected = saved[[field]] %||% (l$guess[[field]] %|na|% ch[1]), width = "150px")
      }
      shiny::tagList(
        shiny::br(),
        shiny::p(l$summary),
        if (l$format == "table") {
          shiny::tagList(
            shiny::h4("Which column is which?"),
            shiny::div(class = "pc-table", shiny::HTML(paste(pc_html_table(l$preview), collapse = ""))),
            shiny::br(),
            pc_row(
              pick("photo", "Photo", "photo"), pick("x", "Across (x)", "x"), pick("y", "Down (y)", "y"),
              pick("label", "Label", "label"), pick("point", "Point number", "point", TRUE), pick("note", "Note", "note", TRUE)
            ),
            shiny::br(),
            pc_row(
              shiny::selectInput("units", "Positions are in", c("Pixels" = "pixel", "Shares of the photo, 0 to 1" = "fraction"), width = "240px")
            )
          )
        },
        if (l$format %in% c("table", "coralnet")) {
          shiny::radioButtons("first_pixel", "The top left pixel is counted as", c("0" = "0", "1" = "1"), inline = TRUE)
        },
        shiny::checkboxInput("replace_points", "Replace points of photos that already have some", FALSE, width = "100%"),
        shiny::actionButton("import", "Import points", class = "btn-primary")
      )
    })
    shiny::observeEvent(input$import, {
      p <- proj()
      l <- shiny::req(rv$looked)
      cols <- NULL
      if (l$format == "table") {
        cols <- c(photo = input$col_photo, x = input$col_x, y = input$col_y, label = input$col_label, point = input$col_point, note = input$col_note)
        cols <- cols[nzchar(cols)]
        p$settings[["columns"]] <- paste(names(cols), cols, sep = "=", collapse = ";")
      }
      photos <- clean_path(input$point_photos)
      before <- nrow(p$points)
      ok <- change(add_points(
        p, l$path,
        columns = cols, photos = if (nzchar(photos)) photos,
        units = input$units %||% "pixel", first_pixel = as.numeric(input$first_pixel %||% 0),
        replace = isTRUE(input$replace_points), copy_photos = isTRUE(input$photo_copy)
      ), wait = "Importing points")
      if (ok) {
        q <- rv$project
        say(paste(format(nrow(q$points) - before, big.mark = ","), "points added."))
        lost <- sum(is.na(q$photos$image_path))
        if (lost > 0L) say(paste(lost, "photos were not found. Add their folder under Photos, and they will be linked by name."), "warning", 15)
        rv$looked <- NULL
        after_import()
      }
    })
    shiny::observeEvent(input$place, {
      ok <- change(place_points(
        proj(),
        n = input$n_points, layout = input$layout, rows = input$n_rows,
        columns = input$n_cols, margin = input$margin / 100, seed = sample.int(1e6, 1)
      ), "Points placed.", wait = "Placing points")
      if (ok) after_import()
    })

    # Site, transect, and depth from names
    output$name_parts <- shiny::renderUI({
      p <- proj()
      if (nrow(p$photos) == 0L) {
        return(pc_muted("Add photos first."))
      }
      parts <- pc_name_parts(p$photos)
      ch <- stats::setNames(names(parts), paste0(vapply(parts, function(v) v[!is.na(v)][1], character(1)), " (", names(parts), ")"))
      pick <- function(id, label) shiny::selectizeInput(id, label, ch, multiple = TRUE, width = "250px", options = list(placeholder = "Not in the name"))
      shiny::tagList(
        shiny::p("Example: ", shiny::strong(p$photos$image_id[1])),
        pc_row(pick("part_site", "Site"), pick("part_transect", "Transect"), pick("part_depth", "Depth (m)"), pick("part_date", "Date")),
        shiny::br(),
        shiny::tableOutput("part_preview"),
        shiny::actionButton("part_save", "Save for all photos", class = "btn-primary")
      )
    })
    part_table <- shiny::reactive({
      p <- proj()
      shiny::req(nrow(p$photos) > 0L)
      pc_info_from_names(p$photos, input$part_site, input$part_transect, input$part_depth, input$part_date)
    })
    output$part_preview <- shiny::renderTable(
      {
        x <- shiny::req(part_table())
        shiny::req(ncol(x) > 1L)
        x <- x[unique(round(seq(1, nrow(x), length.out = min(6, nrow(x))))), ]
        if ("survey_date" %in% names(x)) x$survey_date <- as.character(x$survey_date)
        names(x)[1] <- "photo"
        if ("depth_m" %in% names(x)) x$depth_m <- format(x$depth_m, trim = TRUE)
        x
      },
      na = ""
    )
    shiny::observeEvent(input$part_save, {
      x <- part_table()
      if (ncol(x) < 2L) {
        say("Pick at least one part.", "warning")
      } else {
        change(set_photo_info(proj(), info = x), "Saved for all photos.")
      }
    })
    shiny::observe({
      p <- proj()
      shiny::updateSelectizeInput(session, "info_photos", choices = p$photos$image_id, selected = shiny::isolate(input$info_photos), server = TRUE)
    })
    shiny::observeEvent(input$info_set, {
      p <- proj()
      if (nzchar(input$info_set)) {
        shiny::updateSelectizeInput(session, "info_photos", choices = p$photos$image_id, selected = p$photos$image_id[if (input$info_set == "all") TRUE else pc_in_set(p$photos, input$info_set)], server = TRUE)
      }
    })
    shiny::observeEvent(input$info_save, {
      ids <- need(input$info_photos, "Choose photos first.")
      x <- tibble::tibble(image_id = ids)
      if (nzchar(trimws(input$info_site))) x$site <- trimws(input$info_site)
      if (nzchar(trimws(input$info_transect))) x$transect <- trimws(input$info_transect)
      if (nzchar(trimws(input$info_depth))) x$depth_m <- suppressWarnings(as.numeric(input$info_depth))
      if (nzchar(trimws(input$info_date))) x$survey_date <- as.Date(trimws(input$info_date), optional = TRUE)
      if (ncol(x) == 1L) {
        say("Type at least one value.", "warning")
      } else if (anyNA(x)) {
        say("Depth must be a number, and the date must look like 2026-12-31.", "warning")
      } else {
        change(set_photo_info(proj(), info = x), paste("Saved for", length(ids), "photos."))
      }
    })
    shiny::observeEvent(input$info_table, {
      f <- need(clean_path(input$info_path), "Choose a table first.")
      change(set_photo_info(proj(), info = f), "Photo details added.")
    })

    # Labels --------------------------------------------------------------------
    bump <- function() rv$labels_v <- rv$labels_v + 1
    shiny::observeEvent(input$read_labels, {
      f <- need(clean_path(input$label_path), "Choose a label list first.")
      if (change(set_labels(proj(), f), "Label list read.")) bump()
    })
    shiny::observeEvent(input$add_label, {
      code <- need(trimws(input$new_label), "Type a code.")
      name <- if (nzchar(trimws(input$new_label_name))) trimws(input$new_label_name) else code
      if (code %in% proj()$labels$label) {
        say("That code is already in the list.", "warning")
      } else if (change(set_labels(proj(), tibble::tibble(label = code, name = name, group = name)), "Label added.")) {
        bump()
        shiny::updateTextInput(session, "new_label", value = "")
        shiny::updateTextInput(session, "new_label_name", value = "")
      }
    })
    groupings <- function(p) {
      extra <- setdiff(names(p$labels), c("label", "name", "group", "color", "include"))
      c("Main" = "group", stats::setNames(extra, extra))
    }
    shiny::observe({
      p <- proj()
      g <- groupings(p)
      for (id in c("grouping", "res_grouping")) {
        cur <- shiny::isolate((if (id == "grouping") rv$new_set) %||% input[[id]])
        shiny::updateSelectInput(session, id, choices = g, selected = if (isTRUE(cur %in% g)) cur else "group")
      }
      rv$new_set <- NULL
    }) |> shiny::bindEvent(rv$labels_v)
    shiny::observeEvent(input$add_grouping, {
      name <- need(trimws(input$new_grouping), "Give the new set a name.")
      p <- proj()
      if (name %in% names(p$labels)) {
        say("There is already a set with that name.", "warning")
      } else if (change(set_groups(p, data.frame(label = character(), group = character()), grouping = name))) {
        rv$new_set <- name
        bump()
      }
    })
    current_grouping <- function() {
      g <- input$grouping %||% "group"
      if (g %in% names(rv$project$labels)) g else "group"
    }
    output$label_table <- shiny::renderUI({
      rv$labels_v
      input$grouping
      p <- shiny::isolate(proj())
      pc_label_table(p, shiny::isolate(current_grouping()), used_only = isTRUE(input$labels_used))
    })
    shiny::observeEvent(input$label_edit, {
      e <- input$label_edit
      p <- proj()
      at <- match(e$label, p$labels$label)
      field <- if (identical(e$field, "group")) current_grouping() else e$field
      shiny::req(!is.na(at), field %in% names(p$labels))
      v <- e$value
      if (is.character(v) && !nzchar(trimws(v))) v <- p$labels$name[at]
      p$labels[[field]][at] <- if (is.character(v)) trimws(v) else v
      change(save_project(p, "labels"))
      rv$redraw <- rv$redraw + 1
      if (e$field %in% c("name", "color")) rv$buttons_v <- (rv$buttons_v %||% 0) + 1
    })
    regroup <- function(group) {
      ticks <- need(as.character(unlist(input$label_ticks)), "Tick the labels first.")
      p <- proj()
      to <- group %||% p$labels$name[match(ticks, p$labels$label)]
      if (change(set_groups(p, data.frame(label = ticks, group = to), grouping = current_grouping()))) bump()
    }
    shiny::observeEvent(input$group_apply, regroup(need(trimws(input$group_name), "Type the name of the group.")))
    shiny::observeEvent(input$group_split, regroup(NULL))
    shiny::observeEvent(input$labels_ok, {
      p <- proj()
      p$settings[["labels_checked"]] <- format(Sys.time(), "%Y-%m-%d %H:%M")
      change(save_project(p, "settings"), "Noted.")
      go("Points")
    })

    # Points --------------------------------------------------------------------
    points_here <- function(p, id) p$points[p$points$image_id == id, ]
    shiny::observe({
      p <- proj()
      s <- p$photos
      ch <- list("Photos" = c("All photos" = "all", "Not finished" = "open", "Not reviewed" = "new", "With flagged points" = "flag", "Changed" = "edit"))
      sets <- pc_photo_sets(s)
      if (length(sets) > 0L) ch[["Site and transect"]] <- sets
      cur <- shiny::isolate(input$photo_filter)
      shiny::updateSelectInput(session, "photo_filter", choices = ch, selected = if (isTRUE(cur %in% unlist(ch))) cur else "all")
      cur <- shiny::isolate(input$comp_from)
      ch3 <- list(" " = c("Choose one by one" = "", "All photos" = "all"), "Site and transect" = sets, "Folder" = pc_folder_sets(s))
      shiny::updateSelectInput(session, "info_set", choices = ch3[lengths(ch3) > 0L], selected = "")
      ch2 <- list("Photos" = c("All photos" = "all", "Photo open in Points" = "this"), "Site and transect" = sets, "Folder" = pc_folder_sets(s))
      shiny::updateSelectInput(session, "comp_from", choices = ch2[lengths(ch2) > 0L], selected = if (isTRUE(cur %in% unlist(ch2))) cur else "all")
    }) |> shiny::bindEvent(rv$project$photos)

    shown_photos <- shiny::reactive({
      p <- proj()
      f <- input$photo_filter %||% "all"
      id <- p$photos$image_id
      pt <- p$points
      keep <- switch(f,
        all = rep(TRUE, length(id)),
        open = id %in% pt$image_id[is.na(pt$label) | pt$label == ""],
        new = !p$photos$reviewed,
        flag = id %in% pt$image_id[pt$flagged],
        edit = id %in% p$history$image_id[!p$history$undone],
        pc_in_set(p$photos, f)
      )
      id[keep]
    })
    # The open photo stays in the list until another is chosen, so finishing a
    # photo does not make it vanish.
    listed <- shiny::reactive({
      id <- shown_photos()
      all <- proj()$photos$image_id
      all[all %in% c(id, rv$photo)]
    })
    shiny::observe({
      p <- proj()
      thumb <- store("thumbs", p$photos)
      session$sendCustomMessage("pc_list", list(rows = pc_photo_rows(p, listed()), current = rv$photo, thumb = thumb))
    })
    shiny::observeEvent(input$pick_photo, rv$photo <- input$pick_photo$value)
    step_photo <- function(n) {
      id <- listed()
      at <- match(rv$photo, id)
      to <- if (is.na(at)) 1L else at + n
      if (to < 1L || to > length(id)) say(if (n > 0) "That was the last photo in the list." else "This is the first photo in the list.") else rv$photo <- id[to]
    }
    shiny::observeEvent(input$prev_photo, step_photo(-1L))
    shiny::observeEvent(input$next_photo, step_photo(1L))
    shiny::observeEvent(rv$photo, {
      shiny::updateCheckboxInput(session, "photo_done", value = isTRUE(rv$project$photos$reviewed[match(rv$photo, rv$project$photos$image_id)]))
    })
    shiny::observeEvent(input$photo_done,
      {
        p <- shiny::req(rv$project)
        id <- shiny::req(rv$photo)
        at <- match(id, p$photos$image_id)
        if (!is.na(at) && !identical(p$photos$reviewed[at], input$photo_done)) {
          left <- sum(is.na(points_here(p, id)$label))
          if (input$photo_done && left > 0L) say(paste(left, "points on this photo still have no label."), "warning")
          change(mark_reviewed(p, id, input$photo_done))
        }
      },
      ignoreInit = TRUE
    )

    # Send the open photo and its points to the editor.
    shiny::observe({
      rv$redraw
      rv$labels_v
      id <- shiny::req(rv$photo)
      p <- shiny::isolate(proj())
      at <- match(id, p$photos$image_id)
      shiny::req(!is.na(at))
      session$sendCustomMessage("pc_photo", pc_editor_message(p, at, store(p$photos[at, ], if (isTRUE(input$corrected)) "corrected" else "full")))
    })
    output$no_photo <- shiny::renderText({
      p <- rv$project
      if (is.null(p) || nrow(p$photos) == 0L) {
        "Add photos or points under Import."
      } else {
        ph <- p$photos[match(rv$photo, p$photos$image_id), ]
        if (isTRUE(file.exists(ph$image_path))) {
          paste0("The file ", ph$image_file, " is damaged and cannot be opened.")
        } else {
          paste0("The photo ", ph$image_file, " was not found. Add its folder under Import.")
        }
      }
    })
    output$mode_help <- shiny::renderText(switch(input$mode %||% "select",
      select = "Click a point, then a label. Click an outline to change it.",
      move = "Drag a point. Move points only when they are not where they were placed.",
      shift = "Drag anywhere to move all points together.",
      scale = "Click both ends of something you know the length of.",
      length = "Click along it. Press Enter to finish.",
      area = "Click around it. Click the first corner or press Enter to finish."
    ))
    shiny::observeEvent(input$show_text, session$sendCustomMessage("pc_view", list(labels = input$show_text)))
    shiny::observeEvent(input$point_filter, session$sendCustomMessage("pc_view", list(filter = input$point_filter)))
    shiny::observe({
      css <- paste0("brightness(", input$bright, "%) contrast(", input$contrast, "%) saturate(", input$saturate, "%)", if (isTRUE(input$sharp)) " url(#pc-sharp)")
      session$sendCustomMessage("pc_view", list(css = css))
    })
    shiny::observeEvent(input$view_reset, {
      for (i in c("bright", "contrast", "saturate")) shiny::updateSliderInput(session, i, value = 100)
      for (i in c("sharp", "corrected")) shiny::updateCheckboxInput(session, i, value = FALSE)
    })
    shiny::observeEvent(input$pc_say, say(input$pc_say$text, id = "tip"))
    # Options are kept with the project.
    for (i in c("opt_name", "opt_reason")) {
      local({
        id <- i
        shiny::observeEvent(input[[id]],
          {
            p <- shiny::req(rv$project)
            v <- if (isTRUE(input[[id]])) "yes" else "no"
            if (!identical(unname(p$settings[id]), v) && !(v == "no" && is.na(p$settings[id]))) {
              p$settings[[id]] <- v
              change(save_project(p, "settings"))
            }
          },
          ignoreInit = TRUE
        )
      })
    }

    output$label_list <- shiny::renderUI({
      rv$labels_v
      rv$buttons_v
      p <- shiny::isolate(proj())
      shiny::HTML(pc_label_buttons(p))
    })
    shiny::observe({
      rv$labels_v
      p <- shiny::isolate(proj())
      used <- p$labels$label[p$labels$label %in% p$points$label]
      ch <- stats::setNames(used, paste(used, p$labels$name[match(used, p$labels$label)]))
      shiny::updateSelectInput(session, "gallery_label", choices = ch)
      shiny::updateSelectInput(session, "point_filter", choices = c("Every point" = "all", "Without a label" = "open", "Flagged" = "flagged", stats::setNames(paste0("label:", used), names(ch))))
    })

    selected <- shiny::reactive(as.integer(unlist(input$pc_selected)))
    output$point_info <- shiny::renderUI({
      p <- proj()
      id <- shiny::req(rv$photo)
      q <- points_here(p, id)
      q <- q[q$point_id %in% selected(), ]
      if (nrow(q) == 0L) {
        n <- points_here(p, id)
        return(shiny::tagList(
          shiny::h3(id),
          pc_muted(sprintf("%d points, %d without a label.", nrow(n), sum(is.na(n$label)))),
          if (nrow(n) > 0L && all(is.na(n$x_px))) shiny::p(class = "pc-warn", "These points came from an Excel workbook, which has labels but no positions.")
        ))
      }
      one <- nrow(q) == 1L
      lab <- unique(q$label)
      name <- if (length(lab) == 1L) p$labels$name[match(lab, p$labels$label)] else "Different labels"
      was <- one && !is.na(q$raw_label) && !identical(q$raw_label, q$label)
      note <- unique(q$note)
      shiny::tagList(
        shiny::h3(if (one) paste("Point", q$point_id) else paste(nrow(q), "points")),
        shiny::p(if (is.na(name)) "No label yet" else name),
        if (was) pc_muted(paste("Originally", q$raw_label)),
        if (one && isTRUE(q$moved)) pc_muted("Moved from its original position"),
        shiny::textInput("note", "Note", value = if (length(note) == 1L && !is.na(note)) note else "", placeholder = "Such as a disease code", width = "100%"),
        pc_row(
          shiny::actionButton("note_save", "Save note", class = "btn-sm"),
          shiny::actionButton("flag", if (all(q$flagged)) "Remove flag" else "Flag to check", class = "btn-sm")
        ),
        shiny::br()
      )
    })
    same_photo <- function(e) identical(e$photo, rv$photo)
    edit <- function(code) {
      ok <- change(code)
      rv$redraw <- rv$redraw + 1
      ok
    }
    toggle_flag <- function(ids) {
      if (length(ids) == 0L) {
        return(say("Click a point first."))
      }
      q <- points_here(proj(), rv$photo)
      edit(flag_points(proj(), rv$photo, ids, flagged = !all(q$flagged[q$point_id %in% ids])))
    }
    shiny::observeEvent(input$flag, toggle_flag(selected()))
    shiny::observeEvent(input$note_save, {
      ids <- selected()
      shiny::req(length(ids) > 0L)
      p <- proj()
      q <- points_here(p, rv$photo)
      note <- trimws(input$note)
      edit(note_points(p, rv$photo, ids, note = if (nzchar(note)) note else NA_character_))
    })

    # Moves wait here until there is a reason for them.
    do_move <- function(e, reason) {
      p <- proj()
      if (e$type == "shift") {
        edit(shift_points(p, e$photo, e$dx, e$dy, reason))
      } else {
        ids <- as.integer(unlist(e$points))
        q <- points_here(p, e$photo)
        q <- q[match(ids, q$point_id), ]
        size <- p$photos[match(e$photo, p$photos$image_id), ]
        edit(move_points(p, e$photo, ids,
          x = pmin(pmax(q$x_px + e$dx, 0), size$image_width - 1),
          y = pmin(pmax(q$y_px + e$dy, 0), size$image_height - 1), reason
        ))
      }
    }
    shiny::observeEvent(input$pc_event, {
      e <- input$pc_event
      p <- shiny::req(rv$project)
      if (e$type == "undo") {
        return(undo())
      }
      ids <- as.integer(unlist(e$points))
      if (e$type == "label") {
        # The editor already shows the new label, so only redraw if it failed.
        open <- function(q) sum(is.na(points_here(q, e$photo)$label))
        before <- open(p)
        if (!change(relabel_points(p, e$photo, ids, e$label))) {
          rv$redraw <- rv$redraw + 1
        } else if (before > 0L && open(rv$project) == 0L) {
          say("Every point on this photo has a label. Press N for the next photo.")
        }
      } else if (e$type == "flag") {
        if (same_photo(e)) toggle_flag(ids)
      } else if (e$type %in% c("move", "shift")) {
        reason <- trimws(input$reason %||% "")
        if (nzchar(reason) || !isTRUE(input$opt_reason)) {
          do_move(e, if (nzchar(reason)) reason else "No reason given")
        } else {
          rv$pending <- e
          shiny::showModal(shiny::modalDialog(
            title = "Why are you moving points?",
            shiny::p("The reason is saved with the edit history, so others can follow what was changed. It is used until you change it."),
            shiny::textInput("ask_reason", NULL, placeholder = "Photo was cropped after it was labeled", width = "100%"),
            footer = shiny::tagList(
              shiny::actionButton("move_no", "Do not move"),
              shiny::actionButton("move_yes", "Move", class = "btn-primary")
            )
          ))
        }
      } else if (e$type %in% c("shape", "shape_drop", "scale")) {
        change_shape(e)
      }
    })
    shiny::observeEvent(input$move_yes, {
      r <- need(trimws(input$ask_reason), "Type a short reason.")
      shiny::removeModal()
      shiny::updateTextInput(session, "reason", value = r)
      do_move(rv$pending, r)
      rv$pending <- NULL
    })
    shiny::observeEvent(input$move_no, {
      shiny::removeModal()
      rv$pending <- NULL
      rv$redraw <- rv$redraw + 1
    })
    undo <- function() {
      last <- if (length(trail) > 0L) trail[[length(trail)]] else list(kind = "points")
      if (last$kind == "shape") {
        trail[[length(trail)]] <<- NULL
        p <- proj()
        p$measurements <- last$measurements
        p$photos$px_per_cm <- unname(last$scales[match(p$photos$image_id, names(last$scales))])
        change(save_project(p, c("photos", "measurements")))
        say(paste0(last$text, " undone on ", last$photo, "."), time = 3, id = "undo")
        rv$photo <- last$photo
        rv$redraw <- rv$redraw + 1
        return()
      }
      h <- proj()$history
      live <- h$edit_id[!h$undone]
      if (length(live) == 0L) {
        return(say("There is nothing to undo.", time = 3, id = "undo"))
      }
      last <- h[h$edit_id == max(live), ]
      if (edit(undo_edit(proj()))) {
        if (length(trail) > 0L) trail[[length(trail)]] <<- NULL
        words <- c(relabel = "Label", move = "Move", shift = "Shift", flag = "Flag", unflag = "Flag", note = "Note")
        say(paste0(words[last$action[1]] %|na|% "Edit", " undone on ", last$image_id[1], "."), time = 3, id = "undo")
        rv$photo <- last$image_id[1]
      }
    }
    shiny::observeEvent(input$undo, undo())

    # Outlines, lengths, and scales. The editor has already drawn the change, so
    # the photo is only sent again if saving failed.
    change_shape <- function(e) {
      p <- proj()
      before <- list(
        kind = "shape", photo = e$photo, measurements = p$measurements,
        scales = stats::setNames(p$photos$px_per_cm, p$photos$image_id)
      )
      x <- as.numeric(unlist(e$x))
      y <- as.numeric(unlist(e$y))
      blank <- function(v) if (nzchar(trimws(v %||% ""))) trimws(v) else NA_character_
      if (e$type == "scale") {
        before$text <- "Scale"
        ids <- if (isTRUE(e$all)) pc_same_size(p, e$photo) else e$photo
        ok <- change(set_photo_scale(p, ids, photo_scale(x, y, e$cm)), paste0("Scale saved for ", length(ids), if (length(ids) == 1L) " photo." else " photos."))
      } else if (e$type == "shape_drop") {
        before$text <- "Delete"
        ok <- change(remove_measurement(p, as.integer(e$id)))
      } else if (as.integer(e$id) %in% p$measurements$measure_id) {
        before$text <- "Change"
        ok <- change(update_measurement(p, as.integer(e$id), x, y, name = blank(e$name), label = blank(e$label)))
      } else {
        before$text <- if (e$kind == "area") "Area" else "Length"
        ok <- change({
          q <- add_measurement(p, e$photo, e$kind, x, y, name = blank(e$name), label = blank(e$label))
          # Keep the number the editor gave it.
          q$measurements$measure_id[nrow(q$measurements)] <- as.integer(e$id)
          save_project(q, "measurements")
          q
        })
      }
      if (ok) trail[[length(trail) + 1L]] <<- before else rv$redraw <- rv$redraw + 1
    }

    # Checks --------------------------------------------------------------------
    output$issues <- shiny::renderUI({
      x <- find_issues(proj())
      if (nrow(x) == 0L) {
        return(shiny::p("Nothing stands out."))
      }
      shiny::tags$ul(class = "pc-steps", lapply(seq_len(nrow(x)), function(i) {
        shiny::tags$li(
          shiny::span(class = "what", x$text[i]),
          shiny::span(class = "pc-muted", x$detail[i]),
          if (!is.na(x$go[i])) shiny::tags$a(href = "#", `data-pc` = "issue", `data-value` = x$go[i], "Show")
        )
      }))
    })
    shiny::observeEvent(input$issue, {
      v <- strsplit(input$issue$value, "|", fixed = TRUE)[[1]]
      go(v[1])
      if (v[1] == "Points") {
        if (v[2] == "photo") {
          rv$photo <- v[3]
        } else {
          shiny::updateSelectInput(session, "photo_filter", selected = v[2])
          p <- proj()$points
          hit <- if (v[2] == "flag") p$image_id[p$flagged] else p$image_id[is.na(p$label) | p$label == ""]
          if (length(hit) > 0L) rv$photo <- hit[1]
        }
      }
    })
    shiny::observeEvent(input$gallery, {
      need(input$gallery_label, "There are no labeled points yet.")
      rv$gallery <- run(pc_label_crops(proj(), input$gallery_label, input$gallery_n, store("folder")), wait = "Cutting out points")
    })
    output$gallery_view <- shiny::renderUI({
      g <- shiny::req(rv$gallery)
      shiny::tagList(
        pc_muted(sprintf("%d of %s points", nrow(g), format(attr(g, "total"), big.mark = ","))),
        shiny::div(class = "pc-gallery", lapply(seq_len(nrow(g)), function(i) {
          shiny::tags$button(
            type = "button", `data-pc` = "gallery_go", `data-value` = paste(g$point_id[i], g$image_id[i], sep = "|"),
            title = paste(g$image_id[i], "point", g$point_id[i]), shiny::tags$img(src = store("url", g$file[i]), alt = "")
          )
        }))
      )
    })
    shiny::observeEvent(input$gallery_go, {
      v <- input$gallery_go$value
      rv$photo <- sub("^[0-9]+\\|", "", v)
      go("Points")
      id <- as.integer(sub("\\|.*", "", v))
      session$onFlushed(function() session$sendCustomMessage("pc_pick", list(points = list(id), zoom = 1, wait = TRUE)))
    })
    shiny::observeEvent(input$check_photos, {
      p <- proj()
      ok <- p$photos[!is.na(p$photos$image_path) & file.exists(dplyr::coalesce(p$photos$image_path, "")), ]
      need(ok$image_id, "Add photos first.")
      x <- run(check_photos(ok$image_path), wait = "Checking photos")
      shiny::req(x)
      x$image_id <- ok$image_id
      pc_save_csv(x, project_path(p, "quality", "photo_check.csv"))
      rv$photo_check <- x
    })
    output$photo_check <- shiny::renderUI({
      x <- shiny::req(rv$photo_check)
      y <- x[x$check != "", ]
      if (nrow(y) == 0L) {
        return(shiny::p("Nothing stands out."))
      }
      shiny::tags$ul(class = "pc-steps", lapply(seq_len(nrow(y)), function(i) {
        shiny::tags$li(
          shiny::span(class = "what", shiny::tags$a(href = "#", `data-pc` = "issue", `data-value` = paste0("Points|photo|", y$image_id[i]), y$image_id[i])),
          shiny::span(y$check[i], if (!is.na(y$similar_to[i])) paste0("(", y$similar_to[i], ")"))
        )
      }))
    })
    shiny::observeEvent(input$overlays, {
      p <- proj()
      ids <- unique(p$points$image_id[!is.na(p$points$x_px)])
      f <- run(one_by_one(ids, "Drawing points on photos", function(id) write_overlays(p, id)))
      if (!is.null(f)) say(paste(length(f), "overlays saved in 4_quality_check/overlays."))
    })
    output$notes_view <- shiny::renderUI({
      x <- pc_notes_view(proj())
      if (nrow(x) == 0L) {
        return(pc_muted("No notes yet."))
      }
      shiny::tagList(
        shiny::div(class = "pc-table", shiny::HTML(paste(pc_html_table(x), collapse = "")))
      )
    })
    output$history <- shiny::renderUI({
      h <- proj()$history
      if (nrow(h) == 0L) {
        return(pc_muted("No edits yet."))
      }
      shiny::tagList(
        shiny::div(class = "pc-table", shiny::HTML(paste(pc_html_table(pc_history_view(h)), collapse = "")))
      )
    })

    # Strips, sheets, and quadrats ----------------------------------------------
    comp_photos <- shiny::reactive({
      p <- proj()
      f <- input$comp_from %||% "all"
      s <- p$photos
      s <- if (f == "this") s[s$image_id == rv$photo, ] else if (f != "all") s[pc_in_set(s, f), ] else s
      s[!is.na(s$image_path) & file.exists(dplyr::coalesce(s$image_path, "")), ]
    })
    output$comp_count <- shiny::renderText(paste(nrow(comp_photos()), "photos"))
    shiny::observeEvent(input$comp_from, {
      f <- input$comp_from
      shiny::updateTextInput(session, "comp_name", value = if (f %in% c("all", "this")) "Transect" else gsub("[|]", " ", sub("^[a-z]+:", "", f)) |> basename())
    })
    comp_file <- function(kind, ext = "jpg") {
      n <- pc_file_name(trimws(input$comp_name))
      project_path(proj(), "composites", paste0(if (nzchar(n)) paste0(n, "_"), kind, ".", ext))
    }
    send_strip <- function() {
      s <- shiny::req(rv$strip)
      p <- proj()
      session$sendCustomMessage("pc_strip", list(items = lapply(seq_len(nrow(s)), function(i) {
        list(
          url = store(p$photos[match(s$image_id[i], p$photos$image_id), ], "small") %||% "", name = s$image_id[i],
          x = s$x[i], y = s$y[i], w = s$width[i], h = s$height[i], match = s$placed_by[i] == "match"
        )
      })))
    }
    lay_out <- function(match) {
      ph <- comp_photos()
      need(ph$image_id, "There are no photos to lay out.")
      if (nrow(ph) > 60L) {
        return(say("Choose one transect or folder first. A strip can hold up to 60 photos.", "warning", 10))
      }
      s <- run(arrange_strip(ph, height = 600, match = match), wait = if (match) "Comparing neighbors" else "Laying out photos")
      shiny::req(s)
      rv$strip <- s
      if (match) {
        n <- sum(s$placed_by == "match")
        say(paste0(n, " of ", nrow(s) - 1L, " neighbors lined up.", if (n < nrow(s) - 1L) " The rest are edge to edge." else ""), time = 10)
      }
      send_strip()
    }
    shiny::observeEvent(input$strip_make, lay_out(FALSE))
    shiny::observeEvent(input$strip_match, lay_out(TRUE))
    shiny::observeEvent(input$strip_moved, {
      s <- shiny::req(rv$strip)
      x <- as.integer(unlist(input$strip_moved$x))
      y <- as.integer(unlist(input$strip_moved$y))
      shiny::req(length(x) == nrow(s))
      hand <- c(FALSE, diff(x) != diff(s$x) | diff(y) != diff(s$y))
      s$x <- x
      s$y <- y
      s$placed_by[hand] <- "hand"
      rv$strip <- s
      run(pc_save_csv(s, comp_file("strip_layout", "csv")))
      rv$saved <- Sys.time()
    })
    output$strip_saved <- shiny::renderUI({
      p <- proj()
      rv$strip
      input$tab
      f <- list.files(project_path(p, "composites"), "strip_layout[.]csv$")
      if (length(f) == 0L) {
        return(NULL)
      }
      pc_row(shiny::selectInput("strip_file", NULL, f, width = "240px"), shiny::actionButton("strip_open", "Open saved layout"))
    })
    shiny::observeEvent(input$strip_open, {
      p <- proj()
      s <- run(pc_read_strip(p, project_path(p, "composites", input$strip_file)))
      shiny::req(s)
      shiny::updateTextInput(session, "comp_name", value = sub("_?strip_layout[.]csv$", "", input$strip_file))
      rv$strip <- s
      send_strip()
    })
    output$strip_info <- shiny::renderText({
      s <- shiny::req(rv$strip)
      p <- project_points(proj())
      if (sum(p$image_id %in% s$image_id & !is.na(p$x_px)) == 0L) {
        return(paste(nrow(s), "photos."))
      }
      q <- locate_on_strip(s, p)
      sprintf(
        "%d photos. %.0f%% of the strip is covered by more than one photo, and %d of %d points fall on reef already counted in an earlier photo.",
        nrow(s), attr(q, "overlap_percent"), sum(q$repeated), nrow(q)
      )
    })
    label_colors <- function(p) stats::setNames(p$labels$color, p$labels$label)
    shiny::observeEvent(input$strip_draw, {
      p <- proj()
      s <- rv$strip
      if (is.null(s)) {
        return(say("Lay out the photos first."))
      }
      k <- input$strip_height / s$height[1]
      big <- s
      big$x <- as.integer(round(s$x * k))
      big$y <- as.integer(round(s$y * k))
      big$width <- as.integer(round(s$width * k))
      big$height <- as.integer(round(s$height * k))
      pts <- if (isTRUE(input$strip_points)) project_points(p)
      f <- run(draw_strip(big, comp_file("strip"), points = pts, colors = label_colors(p)), wait = "Drawing the strip")
      shiny::req(f)
      pc_save_csv(s, comp_file("strip_layout", "csv"))
      if (!is.null(pts)) {
        q <- locate_on_strip(s, pts)
        if (nrow(q) > 0L) pc_save_csv(q[c("image_id", "point_id", "label", "strip_x", "strip_y", "repeated")], comp_file("strip_points", "csv"))
      }
      say(paste0("Saved 5_composites/", basename(f), "."))
    })
    shiny::observeEvent(input$sheet, {
      p <- proj()
      ph <- comp_photos()
      need(ph$image_id, "There are no photos to show.")
      f <- run(plot_contact_sheet(ph, comp_file("contact_sheet"),
        points = if (isTRUE(input$sheet_points) && nrow(p$points) > 0L) project_points(p),
        columns = input$sheet_cols, colors = label_colors(p)
      ), wait = "Drawing the contact sheet")
      if (!is.null(f)) say(paste0("Saved 5_composites/", basename(f), "."))
    })
    shiny::observeEvent(input$cut, {
      p <- proj()
      f <- need(clean_path(input$cut_path), "Choose the long image first.")
      out <- project_path(p, "photos", paste0(pc_file_name(tools::file_path_sans_ext(basename(f))), "_quadrats"))
      if (input$cut_by == "cm" && !isTRUE(input$cut_scale > 0)) {
        return(say("Type how many pixels make one centimeter.", "warning"))
      }
      x <- run(cut_transect(f, out,
        quadrats = if (input$cut_by == "n") input$cut_value, width = if (input$cut_by != "n") input$cut_value,
        px_per_cm = if (input$cut_by == "cm") input$cut_scale
      ), wait = "Cutting the image")
      shiny::req(x)
      say(paste(sum(x$saved), "quadrats saved in", paste0("1_photos/", basename(out), ".")))
      if (isTRUE(input$cut_add) && any(x$saved)) {
        files <- x$image_path[x$saved]
        if (change(add_photos(p, files))) {
          if (input$cut_by == "cm") {
            q <- rv$project
            ids <- q$photos$image_id[q$photos$original_path %in% pc_normalize_path(files)]
            change(set_photo_scale(q, ids, input$cut_scale))
          }
          after_import()
        }
      }
    })
    shiny::observeEvent(input$plan, {
      f <- project_path(proj(), "exports", "Field_sheet.html")
      x <- run(plan_quadrats(input$plan_length, input$plan_n, input$plan_width, input$plan_layout, input$plan_transects, seed = sample.int(1e6, 1), file = f))
      if (!is.null(x)) {
        say("Saved 7_exports/Field_sheet.html.")
        utils::browseURL(f)
      }
    })
    shiny::observeEvent(input$cc, {
      p <- proj()
      ph <- comp_photos()
      need(ph$image_id, "There are no photos to correct.")
      to <- project_path(p, "composites", "color_corrected")
      f <- run(one_by_one(ph$image_path, "Correcting color", function(f) correct_color(f, to, input$cc_strength / 100)))
      if (!is.null(f)) say(paste(length(f), "copies saved in 5_composites/color_corrected."))
    })

    # Results -------------------------------------------------------------------
    shiny::observeEvent(input$results, {
      x <- run(write_results(proj(), input$res_grouping), "Saved in 6_results.", wait = "Calculating")
      if (!is.null(x)) {
        rv$results <- x
        rv$results_v <- rv$results_v + 1
      }
    })
    make_report <- function(format) {
      f <- run(write_report(proj(), format, input$res_grouping), wait = "Writing the report")
      if (!is.null(f)) {
        say(paste0("Saved 6_results/", basename(f), "."))
        utils::browseURL(f)
      }
    }
    shiny::observeEvent(input$report, make_report("html"))
    shiny::observeEvent(input$report_word, make_report("word"))
    output$result_files <- shiny::renderUI({
      rv$results_v
      p <- proj()
      f <- c("Open workbook" = "Results.xlsx", "Open last report" = "Report.html")
      f <- f[file.exists(project_path(p, "results", f))]
      if (length(f) == 0L) {
        return(NULL)
      }
      lapply(names(f), function(n) shiny::tags$button(type = "button", class = "btn btn-link", `data-pc` = "open_file", `data-value` = f[[n]], n))
    })
    shiny::observeEvent(input$open_file, {
      f <- project_path(proj(), "results", basename(input$open_file$value))
      if (file.exists(f)) utils::browseURL(f)
    })
    output$result_view <- shiny::renderUI({
      p <- proj()
      x <- rv$results
      if (is.null(x)) {
        return(pc_muted("Tables, a chart, and an Excel workbook will be saved in 6_results."))
      }
      made <- project_path(p, "results", "Cover_by_site.png")
      f <- file.path(store("folder"), paste0("chart", rv$results_v, ".png"))
      if (!file.exists(f)) file.copy(made, f)
      old <- file.exists(project_path(p, "points", "points.csv")) && file.mtime(project_path(p, "points", "points.csv")) > file.mtime(made) + 1
      shiny::tagList(
        pc_muted(paste0("Written ", format(file.mtime(made), "%B %d, %Y at %H:%M"), ".", if (old) " The points have changed since. Calculate again to include them." else "")),
        shiny::tags$img(class = "pc-chart", src = store("url", f), alt = "Mean cover by category and site"),
        shiny::div(class = "pc-table", shiny::HTML(paste(pc_cover_html(x[["Cover by site"]]), collapse = "")))
      )
    })
    shiny::observe({
      rv$labels_v
      p <- shiny::isolate(proj())
      g <- input$res_grouping %||% "group"
      shiny::req(g %in% names(p$labels))
      shiny::updateSelectInput(session, "plan_class", choices = sort(unique(p$labels[[g]][p$labels$include & p$labels$label %in% p$points$label])))
    })
    export <- function(to, text) {
      few <- function(w) {
        if (grepl("split_by", conditionMessage(w), fixed = TRUE)) {
          say("There are too few transects for separate training, validation, and test sets, so one or more are empty.", "warning", 12)
          invokeRestart("muffleWarning")
        }
      }
      f <- run(withCallingHandlers(export_points(proj(), to, input$res_grouping), warning = few), wait = "Writing files")
      if (!is.null(f)) say(paste0(text, " saved in 7_exports."))
    }
    shiny::observeEvent(input$exp_table, export("table", "Table"))
    shiny::observeEvent(input$exp_coralnet, export("coralnet", "CoralNet file"))
    shiny::observeEvent(input$exp_training, export("training", "Training files"))
    shiny::observeEvent(input$plan_go, {
      num <- function(x) {
        v <- suppressWarnings(as.numeric(strsplit(x, "[^0-9]+")[[1]]))
        sort(unique(v[!is.na(v) & v > 0]))
      }
      need(input$plan_class, "There are no labeled points yet.")
      rv$plan <- run(plan_sample_size(project_points(proj(), input$res_grouping), input$plan_class, photos = num(input$plan_photos), points_per_photo = num(input$plan_points)))
    })
    output$plan_view <- shiny::renderUI({
      x <- shiny::req(rv$plan)
      cover <- attr(x, "cover")
      y <- data.frame(Photos = x$photos, `Points per photo` = x$points_per_photo, `Likely error (plus or minus % cover)` = round(x$ci95_percent, 1), check.names = FALSE)
      shiny::tagList(
        shiny::br(),
        shiny::p(sprintf("Mean cover in your points: %.1f%%. The error is half of a 95%% confidence interval.", cover)),
        shiny::div(class = "pc-table", shiny::HTML(paste(pc_html_table(y), collapse = "")))
      )
    })
  }
}
