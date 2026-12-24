# Small tools for text, tables, and pictures.

pc_esc <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

pc_html_table <- function(x, digits = 1) {
  x <- as.data.frame(x, check.names = FALSE)
  num <- vapply(x, is.numeric, logical(1))
  whole <- vapply(x, function(v) is.numeric(v) && all(v == round(v), na.rm = TRUE), logical(1))
  for (j in which(num)) {
    x[[j]] <- ifelse(is.na(x[[j]]), "", if (whole[j]) format(x[[j]], trim = TRUE) else formatC(x[[j]], format = "f", digits = digits))
  }
  cls <- ifelse(num, " class=\"num\"", "")
  row <- function(v, tag) paste0("<tr>", paste0("<", tag, cls, ">", v, "</", tag, ">", collapse = ""), "</tr>")
  body <- if (nrow(x) > 0L) apply(as.matrix(as.data.frame(lapply(x, pc_esc))), 1, row, tag = "td") else character()
  c("<table><thead>", row(pc_esc(gsub("_", " ", names(x))), "th"), "</thead><tbody>", body, "</tbody></table>")
}

pc_cover_matrix <- function(site) {
  site$site <- as.character(site$site)
  avg <- sort(tapply(site$percent, as.character(site$category), mean), decreasing = TRUE)
  avg <- avg[avg > 0]
  sites <- unique(site$site)
  at <- function(col, s) site[[col]][match(paste(names(avg), s), paste(site$category, site$site))]
  list(
    category = names(avg), sites = sites,
    photos = vapply(sites, function(s) max(site$n_photos[site$site == s]), numeric(1)),
    mean = vapply(sites, function(s) dplyr::coalesce(as.numeric(at("percent", s)), 0), numeric(length(avg))) |> matrix(ncol = length(sites)),
    se = vapply(sites, function(s) as.numeric(at("se_percent", s)), numeric(length(avg))) |> matrix(ncol = length(sites))
  )
}

pc_cover_html <- function(site, plain = FALSE, most = 25L) {
  m <- pc_cover_matrix(site)
  gray <- function(x) if (plain) x else paste0("<span class=\"se\">", x, "</span>")
  cell <- function(v, e) {
    out <- ifelse(v == 0, gray("0"), ifelse(v < 0.05, "&lt;0.1", sprintf("%.1f", v)))
    ifelse(is.na(e) | v < 0.05, out, paste0(out, gray(sprintf(" \u00b1 %.1f", e))))
  }
  row <- function(name, v, e = NA_real_) {
    paste0("<tr><td>", pc_esc(name), "</td>", paste0("<td class=\"num\">", cell(v, e), "</td>", collapse = ""), "</tr>")
  }
  n <- length(m$category)
  top <- if (n > most + 5L) seq_len(most) else seq_len(n)
  rows <- vapply(top, function(i) row(m$category[i], m$mean[i, ], m$se[i, ]), character(1))
  if (n > length(top)) {
    rows <- c(rows, row(paste0("Other, ", n - length(top), " categories"), colSums(m$mean[-top, , drop = FALSE])))
  }
  c(
    "<div class=\"scroll\"><table><thead><tr><th>Category</th>",
    paste0("<th class=\"num\">", pc_esc(m$sites), "<br><span class=\"se\">", m$photos, ifelse(m$photos == 1, " photo", " photos"), "</span></th>"),
    "</tr></thead><tbody>", rows, "</tbody></table></div>"
  )
}

pc_file_name <- function(x) {
  gsub("[^A-Za-z0-9 ._()-]+", "_", x)
}

pc_split_num <- function(x) as.numeric(strsplit(x, ";", fixed = TRUE)[[1]])

pc_normalize_path <- function(path, must_work = FALSE) {
  if (length(path) == 0 || all(is.na(path))) {
    return(path)
  }

  out <- normalizePath(path, winslash = "/", mustWork = must_work)
  out[is.na(path)] <- NA_character_
  out
}

pc_jpeg_rotation <- function(path) {
  b <- readBin(path, "raw", 65536L)
  at <- grepRaw(as.raw(c(0x45, 0x78, 0x69, 0x66, 0, 0)), b, fixed = TRUE)
  if (length(at) == 0L || at + 14L > length(b)) {
    return(1L)
  }
  t <- at + 6L
  little <- b[t] == as.raw(0x49)
  num <- function(pos, n) {
    v <- as.integer(b[pos + seq_len(n) - 1L])
    if (little) v <- rev(v)
    sum(v * 256^(n - seq_len(n)))
  }
  dir <- t + num(t + 4L, 4L)
  if (is.na(dir) || dir + 2L > length(b)) {
    return(1L)
  }
  for (i in seq_len(num(dir, 2L))) {
    e <- dir + 2L + (i - 1L) * 12L
    if (e + 12L > length(b)) break
    if (num(e, 2L) == 274L) {
      return(as.integer(num(e + 8L, 2L)))
    }
  }
  1L
}

# Failed copies leave files that are empty or start with zeros.
pc_is_damaged_photo <- function(path) {
  vapply(path, function(f) {
    if (is.na(f) || !file.exists(f)) {
      return(FALSE)
    }
    b <- readBin(f, "raw", 16L)
    length(b) == 0L || all(b == as.raw(0))
  }, logical(1), USE.NAMES = FALSE)
}

# Pictures are held outside of R's memory, which R does not count. Clear out
# after every 100 million pixels, or long runs fill the computer's memory.
pc_picture_memory <- new.env(parent = emptyenv())
pc_picture_memory$pixels <- 0

pc_open_image <- function(path, ...) {
  img <- magick::image_read(path, ...)[1]
  info <- magick::image_info(img)
  pc_picture_memory$pixels <- pc_picture_memory$pixels + 2 * info$width * info$height
  if (pc_picture_memory$pixels > 1e8) {
    gc(verbose = FALSE)
    pc_picture_memory$pixels <- 0
  }
  img
}

pc_read_small <- function(path, width) {
  ext <- tolower(tools::file_ext(path))
  img <- if (ext %in% c("jpg", "jpeg")) {
    pc_open_image(path, defines = c("jpeg:size" = sprintf("%dx%d", width * 2L, width * 2L)))
  } else {
    pc_open_image(path)
  }
  magick::image_resize(img, sprintf("%dx", width))
}

pc_save_csv <- function(data, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(data, path, na = "")
  invisible(path)
}
