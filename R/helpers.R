# Pieces of the app that do not depend on the reactive state of shiny.

`%||%` <- function(x, y) if (is.null(x)) y else x
`%|na|%` <- function(x, y) if (is.null(x) || length(x) == 0L || is.na(x[1])) y else x

pc_attr <- function(x) gsub("\"", "&quot;", pc_esc(x), fixed = TRUE)

# Recent projects ------------------------------------------------------------

pc_recent_file <- function() file.path(tools::R_user_dir("pointcoralstudio", "data"), "recent_projects.csv")

pc_recent_projects <- function() {
  f <- pc_recent_file()
  if (!file.exists(f)) {
    return(data.frame(name = character(), path = character()))
  }
  x <- readr::read_csv(f, na = "", col_types = readr::cols(.default = "c"), progress = FALSE)
  x[file.exists(file.path(x$path, "project_settings.csv")), ]
}

pc_remember_project <- function(project) {
  if (!interactive()) {
    return(invisible())
  }
  x <- rbind(data.frame(name = project$settings[["name"]], path = project$path), as.data.frame(pc_recent_projects()))
  try(pc_save_csv(utils::head(x[!duplicated(x$path), ], 6), pc_recent_file()), silent = TRUE)
  invisible()
}

# Folder window --------------------------------------------------------------

pc_browse_view <- function(dir, files = FALSE) {
  t <- shiny::tags
  link <- function(input, path, text) t$a(href = "#", `data-pc` = input, `data-value` = path, text)
  inside <- sort(list.dirs(dir, recursive = FALSE, full.names = FALSE))
  inside <- inside[!startsWith(inside, ".")]
  f <- if (files) {
    all <- list.files(dir)
    all <- all[tolower(tools::file_ext(all)) %in% c("cpc", "csv", "tsv", "txt", "xls", "xlsx", "jpg", "jpeg", "png", "tif", "tiff")]
    setdiff(all, inside)
  }
  home <- path.expand("~")
  places <- c(Home = home, Desktop = file.path(home, "Desktop"), Documents = file.path(home, "Documents"), Drives = "/Volumes")
  if (.Platform$OS.type == "windows") places <- c(places, stats::setNames(paste0(LETTERS, ":/"), paste0(LETTERS, ":")))
  places <- places[dir.exists(places)]
  shiny::tagList(
    t$p(lapply(names(places), function(n) shiny::tagList(link("browse_go", places[[n]], n), " \u00a0 "))),
    t$p(t$strong(dir)),
    t$div(
      class = "pc-photos", style = "height:46vh",
      if (dirname(dir) != dir) link("browse_go", dirname(dir), "Up one folder"),
      lapply(inside, function(d) link("browse_go", file.path(dir, d), shiny::tagList(t$strong(d), t$small("folder")))),
      lapply(utils::head(f, 500), function(d) link("browse_file", file.path(dir, d), d))
    ),
    if (length(f) > 500L) pc_muted(paste("Showing 500 of", length(f), "files."))
  )
}

# Import ---------------------------------------------------------------------

# The column match used last time, when this table has the same columns.
pc_saved_columns <- function(project, columns) {
  if (!"columns" %in% names(project$settings)) {
    return(list())
  }
  v <- strsplit(strsplit(project$settings[["columns"]], ";", fixed = TRUE)[[1]], "=", fixed = TRUE)
  v <- stats::setNames(lapply(v, `[`, 2), vapply(v, `[`, character(1), 1))
  if (all(unlist(v) %in% columns)) v else list()
}

# Site, transect, and depth from names ---------------------------------------

pc_name_parts <- function(photos) {
  parts <- strsplit(photos$image_id, "[^A-Za-z0-9.]+")
  n <- min(8L, max(lengths(parts)))
  out <- lapply(seq_len(n), function(i) vapply(parts, function(p) p[i], character(1)))
  names(out) <- paste("part", seq_len(n))
  dir <- dirname(dplyr::coalesce(photos$original_path, photos$image_path))
  out$folder <- ifelse(is.na(dir), NA, basename(dir))
  out[["folder above"]] <- ifelse(is.na(dir), NA, basename(dirname(dir)))
  out[["second folder above"]] <- ifelse(is.na(dir), NA, basename(dirname(dirname(dir))))
  out
}

# Dates as people write them in names: 02_Sep_2009, 2009-09-02, 20090902.
# Spanish month names are accepted too.
pc_parse_date <- function(x) {
  es <- c(ene = "Jan", feb = "Feb", mar = "Mar", abr = "Apr", may = "May", jun = "Jun", jul = "Jul", ago = "Aug", sep = "Sep", oct = "Oct", nov = "Nov", dic = "Dec")
  mon <- c(stats::setNames(1:12, tolower(month.abb)), stats::setNames(match(es, month.abb), names(es)))
  one <- function(v) {
    if (is.na(v)) {
      return(NA_character_)
    }
    m <- regmatches(v, regexec("([0-9]{1,2})[^0-9A-Za-z]*([A-Za-z]{3})[A-Za-z]*[^0-9A-Za-z]*([0-9]{4})", v))[[1]]
    if (length(m) == 4L && tolower(m[3]) %in% names(mon)) {
      return(sprintf("%s-%02d-%02d", m[4], mon[[tolower(m[3])]], as.integer(m[2])))
    }
    m <- regmatches(v, regexec("((?:19|20)[0-9]{2})[^0-9]?([01][0-9])[^0-9]?([0-3][0-9])", v, perl = TRUE))[[1]]
    if (length(m) == 4L) paste(m[2:4], collapse = "-") else NA_character_
  }
  as.Date(vapply(x, one, character(1), USE.NAMES = FALSE), optional = TRUE)
}

pc_info_from_names <- function(photos, site = NULL, transect = NULL, depth = NULL, date = NULL) {
  parts <- pc_name_parts(photos)
  glue <- function(use) {
    use <- intersect(use, names(parts))
    m <- do.call(cbind, parts[use])
    apply(m, 1, function(v) {
      v <- v[!is.na(v) & v != ""]
      if (length(v) == 0L) NA_character_ else paste(v, collapse = "_")
    })
  }
  out <- data.frame(image_id = photos$image_id)
  if (length(site) > 0L) out$site <- glue(site)
  if (length(transect) > 0L) out$transect <- glue(transect)
  if (length(depth) > 0L) {
    v <- glue(depth)
    out$depth_m <- suppressWarnings(as.numeric(regmatches(v, gregexpr("[0-9]+([.][0-9]+)?", v)) |>
      vapply(function(x) if (length(x) == 0L) NA_character_ else x[1], character(1))))
  }
  if (length(date) > 0L) out$survey_date <- pc_parse_date(glue(date))
  out
}

# Choosing photos ------------------------------------------------------------

pc_photo_sets <- function(photos) {
  x <- unique(data.frame(site = photos$site, transect = photos$transect))
  x <- x[!is.na(x$site) | !is.na(x$transect), ]
  if (nrow(x) == 0L) {
    return(character())
  }
  x <- x[order(x$site, x$transect), ]
  many <- names(which(table(x$site) > 1L))
  whole <- stats::setNames(paste0("site:", many), rep_len(paste("All of", many), length(many)))
  one <- stats::setNames(
    paste0("set:", dplyr::coalesce(x$site, ""), "|", dplyr::coalesce(x$transect, "")),
    ifelse(is.na(x$site), x$transect, ifelse(is.na(x$transect), x$site, paste(x$site, x$transect, sep = ", ")))
  )
  c(whole, one)
}

pc_folder_sets <- function(photos) {
  d <- dirname(dplyr::coalesce(photos$original_path, photos$image_path))
  d <- sort(unique(d[!is.na(d)]))
  if (length(d) == 0L) {
    return(character())
  }
  # Use as much of the path as it takes to tell the folders apart.
  parts <- strsplit(d, "/", fixed = TRUE)
  for (n in 2:max(2L, lengths(parts))) {
    name <- vapply(parts, function(p) paste(utils::tail(p, n), collapse = "/"), character(1))
    if (!anyDuplicated(name)) break
  }
  stats::setNames(paste0("folder:", d), name)
}

pc_in_set <- function(photos, set) {
  kind <- sub(":.*", "", set)
  v <- sub("^[a-z]+:", "", set)
  switch(kind,
    site = photos$site %in% v,
    set = paste0(dplyr::coalesce(photos$site, ""), "|", dplyr::coalesce(photos$transect, "")) == v,
    folder = dirname(dplyr::coalesce(photos$original_path, photos$image_path)) %in% v,
    rep(FALSE, nrow(photos))
  )
}

pc_same_size <- function(project, image_id) {
  p <- project$photos
  at <- match(image_id, p$image_id)
  p$image_id[p$image_width %in% p$image_width[at] & p$image_height %in% p$image_height[at]]
}

# HTML pieces ----------------------------------------------------------------

# Rows of the photo list: what is done on each photo.
pc_photo_rows <- function(project, ids) {
  at <- match(project$points$image_id, ids)
  n <- tabulate(at, length(ids))
  open <- tabulate(at[is.na(project$points$label) | project$points$label == ""], length(ids))
  flag <- tabulate(at[project$points$flagged], length(ids))
  seen <- project$photos$reviewed[match(ids, project$photos$image_id)]
  status <- ifelse(n == 0L, "No points", ifelse(open == 0L, paste(n, "labeled"), paste(n - open, "of", n)))
  status <- paste0(status, ifelse(flag > 0L, paste0(", ", flag, " flagged"), ""))
  lapply(seq_along(ids), function(i) list(id = ids[i], status = status[i], full = n[i] > 0L && open[i] == 0L, seen = isTRUE(seen[i])))
}

pc_label_buttons <- function(project) {
  l <- project$labels
  if (nrow(l) == 0L) {
    return("<p class=\"pc-muted\">Add a label list under Labels.</p>")
  }
  used <- tabulate(match(project$points$label, l$label), nrow(l))
  l <- l[order(-used, l$label), ]
  i <- seq_len(nrow(l))
  paste0("<div id=\"label_buttons\">", paste0(
    "<button type=\"button\" class=\"pc-label", ifelse(i <= 9, " pc-quick", ""), "\" data-label=\"", pc_attr(l$label), "\" title=\"", pc_attr(l$name), "\">",
    "<i style=\"background:", pc_attr(l$color), "\"></i><b>", pc_esc(l$label), "</b><span>", pc_esc(ifelse(l$name == l$label, "", l$name)), "</span>",
    ifelse(i <= 9, paste0("<kbd>", i, "</kbd>"), ""), "</button>",
    collapse = ""
  ), "</div>")
}

pc_label_table <- function(project, grouping = "group", used_only = FALSE) {
  l <- project$labels
  if (nrow(l) == 0L) {
    return(pc_muted("The list fills in when you import points or read a label list."))
  }
  used <- tabulate(match(project$points$label, l$label), nrow(l))
  l$used <- used
  if (used_only) l <- l[l$used > 0L, ]
  if (nrow(l) == 0L) {
    return(pc_muted("None of the labels are in use yet."))
  }
  l <- l[order(l[[grouping]], l$label), ]
  box <- function(field, value, width) {
    paste0(
      "<input class=\"form-control input-sm\" style=\"width:", width, "\" data-label-field=\"", field, "\" data-of=\"", pc_attr(l$label),
      "\" value=\"", pc_attr(value), "\" aria-label=\"", field, " of ", pc_attr(l$label), "\"", if (field == "group") " list=\"pc_groups\"", ">"
    )
  }
  rows <- paste0(
    "<tr><td><input type=\"checkbox\" class=\"pc-tick\" value=\"", pc_attr(l$label), "\" aria-label=\"Tick ", pc_attr(l$label), "\"></td><td><b>", pc_esc(l$label), "</b></td><td>",
    box("name", l$name, "230px"), "</td><td>", box("group", l[[grouping]], "230px"), "</td><td><input type=\"color\" data-label-field=\"color\" data-of=\"",
    pc_attr(l$label), "\" value=\"", substr(l$color, 1, 7), "\" aria-label=\"color of ", pc_attr(l$label), "\"></td><td><input type=\"checkbox\" data-label-field=\"include\" data-of=\"",
    pc_attr(l$label), "\"", ifelse(l$include %in% TRUE, " checked", ""), " aria-label=\"count ", pc_attr(l$label), "\"></td><td class=\"num\">", format(l$used, big.mark = ",", trim = TRUE), "</td></tr>",
    collapse = ""
  )
  shiny::HTML(paste0(
    "<datalist id=\"pc_groups\">", paste0("<option value=\"", pc_attr(sort(unique(l[[grouping]]))), "\">", collapse = ""), "</datalist>",
    "<div class=\"pc-table\"><table class=\"table\"><thead><tr><th></th><th>Code</th><th>Name</th><th>Group</th><th>Color</th><th>Count in cover</th><th>Points</th></tr></thead><tbody>",
    rows, "</tbody></table></div>"
  ))
}

# Editor ---------------------------------------------------------------------

pc_editor_message <- function(project, at, url) {
  ph <- project$photos[at, ]
  q <- project$points[project$points$image_id == ph$image_id & !is.na(project$points$x_px), ]
  q <- q[order(q$point_id), ]
  m <- project$measurements[project$measurements$image_id == ph$image_id, ]
  list(
    photo = ph$image_id, url = url, width = ph$image_width, height = ph$image_height,
    colors = as.list(stats::setNames(project$labels$color, project$labels$label)),
    points = lapply(seq_len(nrow(q)), function(i) {
      list(id = q$point_id[i], x = q$x_px[i], y = q$y_px[i], label = q$label[i] %|na|% "", flag = q$flagged[i])
    }),
    scale = if (!is.na(ph$px_per_cm)) ph$px_per_cm, same = length(pc_same_size(project, ph$image_id)),
    next_shape = max(0L, project$measurements$measure_id) + 1L,
    shapes = lapply(seq_len(nrow(m)), function(i) {
      list(
        id = m$measure_id[i], kind = m$kind[i], name = m$name[i] %|na|% "", label = m$label[i] %|na|% "",
        x = pc_split_num(m$x_px[i]), y = pc_split_num(m$y_px[i])
      )
    })
  )
}

# Gives the browser photos it can show. JPEG and PNG files are sent as they
# are. Other formats, very large images, photos with a rotation tag, and
# corrected views are converted once and kept in a temporary folder.
pc_photo_store <- function(session) {
  folder <- tempfile("pointcoralstudio_")
  dir.create(folder)
  session$onSessionEnded(function() unlink(folder, recursive = TRUE))
  files <- new.env(parent = emptyenv())
  thumbs <- NULL
  base <- session$registerDataObj("photo", list(), function(data, req) {
    ask <- shiny::parseQueryString(req$QUERY_STRING)
    f <- if (!is.null(ask$thumb)) thumb(ask$thumb) else if (!is.null(ask$key)) files[[ask$key]]
    if (is.null(f) || !file.exists(f)) {
      return(shiny::httpResponse(404L, "text/plain", "Not found"))
    }
    type <- if (tolower(tools::file_ext(f)) == "png") "image/png" else "image/jpeg"
    shiny::httpResponse(200L, type, list(file = f, owned = FALSE), list("Cache-Control" = "private, max-age=3600"))
  })
  # Small pictures for the photo list, made when they are first scrolled to.
  thumb <- function(id) {
    f <- thumbs$image_path[match(id, thumbs$image_id)]
    out <- file.path(folder, paste0("thumb_", pc_file_name(id), ".jpg"))
    if (!file.exists(out)) {
      if (is.na(f) || !file.exists(f) || pc_is_damaged_photo(f)) {
        return(NULL)
      }
      img <- tryCatch(pc_read_small(f, 150L), error = function(e) NULL)
      if (is.null(img)) {
        return(NULL)
      }
      magick::image_write(magick::image_strip(magick::image_flatten(img)), out, format = "jpeg", quality = 80)
    }
    out
  }
  give <- function(f) {
    key <- paste0("k", sum(utf8ToInt(enc2utf8(f)) * (seq_len(nchar(f)) %% 997 + 1)), "_", nchar(f), "_", round(as.numeric(file.mtime(f))))
    files[[key]] <- f
    paste0(base, "&key=", key)
  }
  function(what, kind = "full") {
    if (identical(what, "folder")) {
      return(folder)
    }
    if (identical(what, "thumbs")) {
      thumbs <<- kind
      return(paste0(base, "&thumb="))
    }
    if (identical(what, "url")) {
      return(give(kind))
    }
    f <- what$image_path
    if (is.na(f) || !file.exists(f) || pc_is_damaged_photo(f)) {
      return(NULL)
    }
    ext <- tolower(tools::file_ext(f))
    plain <- ext %in% c("jpg", "jpeg", "png") && max(what$image_width, what$image_height, 0, na.rm = TRUE) <= 9000 &&
      (ext == "png" || pc_jpeg_rotation(f) <= 1L)
    if (kind == "full" && plain) {
      return(give(f))
    }
    out <- file.path(folder, paste0(kind, "_", pc_file_name(what$image_id), ".jpg"))
    if (!file.exists(out)) {
      img <- if (kind == "small") {
        pc_read_small(f, 600L)
      } else {
        magick::image_resize(pc_open_image(f), if (kind == "corrected") "3000x3000>" else "9000x9000>")
      }
      magick::image_write(magick::image_strip(magick::image_flatten(img)), out, format = "jpeg", quality = 93)
      if (kind == "corrected") {
        done <- correct_color(out, file.path(folder, "corrected"))
        file.rename(done, out)
      }
    }
    give(out)
  }
}

# Checks ---------------------------------------------------------------------

pc_notes_view <- function(project) {
  p <- project$points[!is.na(project$points$note) & project$points$note != "", ]
  p$name <- dplyr::coalesce(project$labels$name[match(p$label, project$labels$label)], "No label")
  x <- dplyr::count(p, .data$note, .data$name, name = "points", sort = TRUE)
  names(x) <- c("Note", "Label under the point", "Points")
  x
}

pc_history_view <- function(h, n = 200) {
  h <- h[order(-h$edit_id), ]
  h <- h[h$edit_id %in% utils::head(unique(h$edit_id), n), ]
  out <- lapply(split(h, factor(h$edit_id, levels = unique(h$edit_id))), function(e) {
    k <- nrow(e)
    from <- paste(unique(dplyr::coalesce(e$old_label, "none")), collapse = ", ")
    what <- switch(e$action[1],
      relabel = paste("Label", from, "to", e$new_label[1]),
      move = , shift = sprintf("Moved %d right, %d down", round(mean(e$new_x - e$old_x)), round(mean(e$new_y - e$old_y))),
      flag = "Flagged", unflag = "Flag removed",
      note = paste0("Note: ", dplyr::coalesce(e$new_note[1], "removed")), e$action[1]
    )
    data.frame(
      Time = e$time[1], Photo = e$image_id[1], Points = if (k > 6L) paste(k, "points") else paste(e$point_id, collapse = ", "),
      Change = what, Reason = e$reason[1], Undone = if (e$undone[1]) "Yes" else ""
    )
  })
  dplyr::bind_rows(out)
}

# Small pictures around points that share a label.
pc_label_crops <- function(project, label, n, folder) {
  p <- project$points[project$points$label %in% label & !is.na(project$points$x_px), ]
  ph <- project$photos[match(p$image_id, project$photos$image_id), ]
  ok <- !is.na(ph$image_path) & file.exists(dplyr::coalesce(ph$image_path, ""))
  p <- p[ok, ]
  if (nrow(p) == 0L) cli::cli_abort("No points with this label have both a photo and a position.")
  total <- nrow(p)
  # Spread the pictures over as many photos as possible.
  p <- p[sample.int(nrow(p)), ]
  turn <- stats::ave(seq_len(nrow(p)), p$image_id, FUN = seq_along)
  p <- utils::head(p[order(turn), ], n)
  p <- p[order(p$image_id), ]
  p$file <- file.path(folder, sprintf("crop_%s_%d.jpg", format(Sys.time(), "%H%M%S"), seq_len(nrow(p))))
  for (id in unique(p$image_id)) {
    f <- project$photos$image_path[match(id, project$photos$image_id)]
    img <- tryCatch(pc_open_image(f), error = function(e) NULL)
    if (is.null(img)) {
      p <- p[p$image_id != id, ]
      next
    }
    info <- magick::image_info(img)
    r <- max(40L, as.integer(round(min(info$width, info$height) / 14)))
    for (i in which(p$image_id == id)) {
      x0 <- p$x_px[i] - r
      y0 <- p$y_px[i] - r
      cut <- magick::image_repage(magick::image_crop(img, sprintf("%dx%d+%d+%d", 2L * r + min(0L, x0), 2L * r + min(0L, y0), max(0L, x0), max(0L, y0))))
      full <- magick::image_composite(magick::image_blank(2L * r, 2L * r, "black"), cut, offset = sprintf("+%d+%d", max(0L, -x0), max(0L, -y0)))
      magick::image_write(magick::image_resize(full, "216x216"), p$file[i], format = "jpeg", quality = 88)
    }
  }
  attr(p, "total") <- total
  p
}

pc_read_strip <- function(project, file) {
  s <- readr::read_csv(file, na = "", progress = FALSE, col_types = readr::cols(
    image_id = "c", image_path = "c", image_width = "i", image_height = "i", width = "i",
    height = "i", x = "i", y = "i", placed_by = "c", match_score = "d", .default = "?"
  ))
  at <- match(s$image_id, project$photos$image_id)
  if (nrow(s) == 0L || anyNA(at)) cli::cli_abort("This layout uses photos that are not in the project.")
  s$image_path <- project$photos$image_path[at]
  s
}

# Results ---------------------------------------------------------------------

# The results written last time, so the page is not empty after reopening.
pc_last_results <- function(project) {
  f <- project_path(project, "results", "tables", "cover_by_site.csv")
  if (!file.exists(f) || !file.exists(project_path(project, "results", "Cover_by_site.png"))) {
    return(NULL)
  }
  list("Cover by site" = readr::read_csv(f, na = "", show_col_types = FALSE, progress = FALSE))
}
