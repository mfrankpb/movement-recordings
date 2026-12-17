# evaluate-recordings.R
#
# Download manager and overview generator for movement recordings stored on
# fitnesscloud.eu.
#
#   1. Fetches the recording index:   GET https://fitnesscloud.eu/api/movement-recordings
#   2. Downloads every binary recording into movement-recordings/cache/
#      (files already present locally are skipped; a local file whose size
#       does not match the index is treated as a truncated download and
#       fetched again)
#   3. Parses the headers of the cached recordings and writes a PDF overview
#      with their metadata to movement-recordings/recordings-overview.pdf
#   4. Builds an interactive 3D playback (HTML) for every WODMREC1 recording
#      in movement-recordings/playback/ - body skeleton plus head and hands,
#      with play button, frame scrubber and a rotatable camera; the file is
#      named <identifier>_<recording start UTC>.html for easy identification
#
# Dependencies: httr, jsonlite, grid, gridExtra, plotly
# Shared format code (header parsers, frame reader, joint table) lives in
# movement-recordings/mrec-io.R.

library(httr)
library(jsonlite)

# ---------------------------------------------------------------------------
# Configuration
# ---------------------------------------------------------------------------
API_BASE_URL <- "https://fitnesscloud.eu/api/movement-recordings"
CACHE_DIR    <- file.path("movement-recordings", "cache")
PDF_PATH     <- file.path("movement-recordings", "recordings-overview.pdf")

dir.create(CACHE_DIR, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------------
# Step 1: fetch the recording index
# ---------------------------------------------------------------------------
cat("Fetching recording index from", API_BASE_URL, "...\n")

resp <- httr::GET(API_BASE_URL, httr::timeout(120))
if (httr::status_code(resp) != 200) {
  stop("Failed to fetch recording index: HTTP ", httr::status_code(resp))
}

index_json   <- httr::content(resp, as = "text", encoding = "UTF-8")
recordings_df <- jsonlite::fromJSON(index_json)$recordings

if (is.null(recordings_df) || nrow(recordings_df) == 0) {
  stop("Recording index is empty.")
}

recordings_df$filename  <- basename(as.character(recordings_df$filename))
recordings_df$size      <- as.numeric(recordings_df$size)
recordings_df$download_url <- paste0(API_BASE_URL, "/", recordings_df$filename)

cat("Index contains", nrow(recordings_df), "recordings.\n")

# ---------------------------------------------------------------------------
# Step 2: download all recordings into the cache (skip files already on disk)
# ---------------------------------------------------------------------------
n_total      <- nrow(recordings_df)
n_downloaded <- 0
n_skipped    <- 0
n_repaired   <- 0
failed       <- character(0)

cat(sprintf("Downloading up to %d recordings into '%s' ...\n", n_total, CACHE_DIR))

for (i in seq_len(n_total)) {
  rec        <- recordings_df[i, ]
  filename   <- rec$filename
  destfile   <- file.path(CACHE_DIR, filename)

  status <- "downloaded"

  # Skip when the file is already on disk with the expected size.
  if (file.exists(destfile)) {
    if (file.size(destfile) == rec$size) {
      status <- "skipped"
    } else {
      status <- "repaired"   # size mismatch -> truncated download, fetch again
    }
  }

  if (status == "downloaded" || status == "repaired") {
    ok <- tryCatch({
      dl <- httr::GET(rec$download_url,
                      httr::write_disk(destfile, overwrite = TRUE),
                      httr::timeout(300))
      httr::stop_for_status(dl)
      TRUE
    }, error = function(e) {
      cat(sprintf("  ERROR downloading %s: %s\n", filename, conditionMessage(e)))
      FALSE
    })
    if (!ok) {
      failed <- c(failed, filename)
      next
    }
  }

  if (status == "downloaded") n_downloaded <- n_downloaded + 1
  if (status == "skipped")    n_skipped    <- n_skipped + 1
  if (status == "repaired")   n_repaired   <- n_repaired + 1

  cat(sprintf("[%d/%d] %-12s %10.1f KB  %s\n",
              i, n_total, status, rec$size / 1024, filename))
}

cat("\n--- Download summary ---------------------------------------------\n")
cat(sprintf("Total in index : %d\n", n_total))
cat(sprintf("Downloaded     : %d\n", n_downloaded + n_repaired))
cat(sprintf("Skipped (hit)  : %d\n", n_skipped))
cat(sprintf("Repaired       : %d\n", n_repaired))
cat(sprintf("Failed         : %d\n", length(failed)))
if (length(failed) > 0) {
  cat("Failed files   :\n")
  for (f in failed) cat("  -", f, "\n")
}
cat("-------------------------------------------------------------------\n")

# ---------------------------------------------------------------------------
# Step 3: metadata overview of the cached recordings (PDF)
# ---------------------------------------------------------------------------
# Only file headers are parsed - no movement data is evaluated yet.
#
# The WODMREC1 container is documented in movement-recordings/file-type.md:
# an 88-byte fixed header followed by six length-prefixed strings
# (Identifier, RecordingId, PlayerUuid, PlatformId, Device, AppVersion),
# then FrameCount frames starting at HeaderSize. Files without the WODMREC1
# magic (an older, undocumented format) are shown as "legacy" with the
# little that can be read from their short header.

library(grid)
library(gridExtra)

# --- shared format code ------------------------------------------------------
# The binary format readers (header parsers, the frame reader, the joint
# table and the recording combiner) live in mrec-io.R, shared with
# export-movement-recordings.R.
mrec_io <- file.path("movement-recordings", "mrec-io.R")
if (!file.exists(mrec_io)) mrec_io <- "mrec-io.R"   # run from inside movement-recordings/
source(mrec_io, encoding = "UTF-8")

cat("\nParsing headers of cached recordings ...\n")

# Upload times from the API index - the fallback date for files whose header
# carries no recording start (the legacy format)
index_upload_ms <- vapply(recordings_df$last_modified, function(s) {
  t <- suppressWarnings(strptime(sub("\\.[0-9]+Z$", "", s),
                                 "%Y-%m-%dT%H:%M:%S", tz = "UTC"))
  if (is.na(t)) NA_real_ else as.numeric(t) * 1000
}, numeric(1))
names(index_upload_ms) <- recordings_df$filename

cached_files <- list.files(CACHE_DIR, pattern = "\\.bin$", full.names = TRUE)
if (length(cached_files) == 0) stop("No cached recordings found.")

rows <- list()
for (path in cached_files) {
  fn  <- basename(path)
  sz  <- file.size(path)

  h <- tryCatch(parse_wodmrec1_header(path), error = function(e) NULL)
  if (!is.null(h)) {
    rows[[length(rows) + 1]] <- list(
      file = fn, file_short = short_filename(fn), format = "WODMREC1",
      identifier = h$identifier, recording_id = h$recording_id,
      player_uuid = h$player_uuid, platform_id = h$platform_id,
      device = h$device, app_version = h$app_version, body_label = h$body_label,
      frames = as.integer(h$frames), part_index = as.integer(h$part_index),
      is_last_part = h$is_last_part, start_utc_ms = h$start_utc_ms,
      duration_s = h$duration_s, sample_rate_hz = h$sample_rate_hz,
      requested_rate = h$requested_rate,
      rate_min = h$rate_min, rate_avg = h$rate_avg, rate_max = h$rate_max,
      size_bytes = sz, valid = h$valid,
      sort_ts = if (!is.na(h$start_utc_ms)) h$start_utc_ms
                else unname(index_upload_ms[fn]))
    next
  }

  h <- tryCatch(parse_legacy_header(path), error = function(e) NULL)
  if (!is.null(h)) {
    rows[[length(rows) + 1]] <- list(
      file = fn, file_short = short_filename(fn), format = "legacy",
      identifier = h$identifier, recording_id = uuid_from_filename(fn),
      player_uuid = NA_character_, platform_id = NA_character_,
      device = NA_character_, app_version = NA_character_,
      body_label = sprintf("legacy, %d joints", h$joint_count),
      frames = as.integer(h$frames), part_index = NA_integer_,
      is_last_part = NA, start_utc_ms = NA_real_,
      duration_s = NA_real_, sample_rate_hz = NA_real_,
      requested_rate = NA_real_, rate_min = NA_real_,
      rate_avg = NA_real_, rate_max = NA_real_,
      size_bytes = sz, valid = NA,
      sort_ts = unname(index_upload_ms[fn]))
    next
  }

  rows[[length(rows) + 1]] <- list(
    file = fn, file_short = short_filename(fn), format = "unreadable",
    identifier = NA_character_, recording_id = uuid_from_filename(fn),
    player_uuid = NA_character_, platform_id = NA_character_,
    device = NA_character_, app_version = NA_character_, body_label = NA_character_,
    frames = NA_integer_, part_index = NA_integer_, is_last_part = NA,
    start_utc_ms = NA_real_, duration_s = NA_real_, sample_rate_hz = NA_real_,
    requested_rate = NA_real_, rate_min = NA_real_,
    rate_avg = NA_real_, rate_max = NA_real_,
    size_bytes = sz, valid = NA,
    sort_ts = unname(index_upload_ms[fn]))
}

meta_df <- do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
rownames(meta_df) <- NULL

# Order by date, newest first. The date is the recording start from the
# header for WODMREC1 files, falling back to the upload time from the API
# index for files whose header carries no start (the legacy format). Parts
# of one recording share their start, so they stay together and keep their
# part order; files without any date sink to the bottom.
meta_df <- meta_df[order(-meta_df$sort_ts, meta_df$recording_id,
                         meta_df$part_index, meta_df$file), , drop = FALSE]

# the date shown in the tables: recording start where available, else upload
meta_df$date_ms <- ifelse(is.na(meta_df$start_utc_ms), meta_df$sort_ts,
                          meta_df$start_utc_ms)

is_wod <- meta_df$format == "WODMREC1"
cat(sprintf("Headers parsed: %d WODMREC1, %d legacy, %d unreadable\n",
            sum(is_wod), sum(meta_df$format == "legacy"),
            sum(meta_df$format == "unreadable")))

# Duplicates: a part can reach the server more than once (see file-type.md).
dup_key <- paste(meta_df$recording_id, meta_df$part_index)[is_wod]
n_duplicates <- sum(duplicated(dup_key))
if (n_duplicates > 0) {
  cat("Duplicate parts (same recording id + part index):", n_duplicates, "\n")
}

## --- per-recording rollup ---------------------------------------------------
rec_key <- ifelse(is.na(meta_df$recording_id), meta_df$file, meta_df$recording_id)

rollup <- data.frame(stringsAsFactors = FALSE)
for (k in unique(rec_key)) {
  idx <- which(rec_key == k)
  g   <- meta_df[idx[1], ]
  rollup <- rbind(rollup, data.frame(
    Recording  = substr(k, 1, 8),
    Identifier = if (is.na(g$identifier)) "-" else g$identifier,
    Format     = g$format,
    Parts      = length(idx),
    Frames     = if (all(is.na(meta_df$frames[idx]))) "-"
                 else formatC(sum(meta_df$frames[idx]), format = "d"),
    Duration   = if (!any(is.finite(meta_df$duration_s[idx]))) "-"
                 else sprintf("%.2f s", sum(meta_df$duration_s[idx], na.rm = TRUE)),
    DateUTC    = if (all(is.na(meta_df$date_ms[idx]))) "-"
                 else format(as.POSIXct(min(meta_df$date_ms[idx], na.rm = TRUE) / 1000,
                                        origin = "1970-01-01", tz = "UTC"),
                             "%Y-%m-%d %H:%M:%S"),
    Device     = if (is.na(g$device) || !nzchar(g$device)) "-" else g$device,
    stringsAsFactors = FALSE))
}

## --- detail table: one row per cached file ----------------------------------
nz <- function(x) { x[is.na(x)] <- "-"; x[!nzchar(x) & x != "-"] <- "-"; x }

detail <- data.frame(
  File       = meta_df$file_short,
  Format     = meta_df$format,
  Identifier = nz(meta_df$identifier),
  RecId      = ifelse(is.na(meta_df$recording_id), "-",
                      substr(meta_df$recording_id, 1, 8)),
  Part       = ifelse(is.na(meta_df$part_index), "-",
                      sprintf("%d%s", meta_df$part_index,
                              ifelse(is.na(meta_df$is_last_part), "",
                                     ifelse(meta_df$is_last_part, "*", "")))),
  Device     = nz(meta_df$device),
  Body       = nz(meta_df$body_label),
  Frames     = ifelse(is.na(meta_df$frames), "-", formatC(meta_df$frames, format = "d")),
  Duration   = ifelse(!is.finite(meta_df$duration_s), "-",
                      sprintf("%.2f s", meta_df$duration_s)),
  Rate       = ifelse(!is.finite(meta_df$sample_rate_hz), "-",
                     sprintf("%.1f Hz", meta_df$sample_rate_hz)),
  DateUTC    = ifelse(is.na(meta_df$date_ms), "-",
                      format(as.POSIXct(meta_df$date_ms / 1000,
                                        origin = "1970-01-01", tz = "UTC"),
                             "%Y-%m-%d %H:%M:%S")),
  Size       = sprintf("%.0f KB", meta_df$size_bytes / 1024),
  Check      = ifelse(is.na(meta_df$valid), "-",
                      ifelse(meta_df$valid, "OK", "BAD")),
  stringsAsFactors = FALSE
)

## --- key figures -------------------------------------------------------------
fmt_count <- function(x) paste(sprintf("%s x%d", names(x), as.integer(x)), collapse = ", ")
ident_tbl <- table(nz(meta_df$identifier))
device_tbl <- table(ifelse(is_wod, nz(meta_df$device), "-"))

kpi <- data.frame(
  Metric = c(
    "Files in cache",
    "Unique recordings",
    "WODMREC1 parts",
    "Legacy files",
    "Unreadable files",
    "Total cache size",
    "Recorded duration (WODMREC1)",
    "Sample rate range (WODMREC1)",
    "Identifiers",
    "Devices (WODMREC1)",
    "App versions (WODMREC1)",
    "Duplicate parts (rec id + part idx)",
    "Files failing header check"),
  Value = c(
    nrow(meta_df),
    length(unique(rec_key)),
    sum(is_wod),
    sum(meta_df$format == "legacy"),
    sum(meta_df$format == "unreadable"),
    sprintf("%.1f MB", sum(meta_df$size_bytes) / 2^20),
    sprintf("%.1f s", sum(meta_df$duration_s[is_wod], na.rm = TRUE)),
    if (sum(is_wod) == 0) "-"
    else sprintf("%.1f - %.1f Hz",
                 suppressWarnings(min(meta_df$sample_rate_hz[is_wod], na.rm = TRUE)),
                 suppressWarnings(max(meta_df$sample_rate_hz[is_wod], na.rm = TRUE))),
    fmt_count(ident_tbl),
    fmt_count(device_tbl),
    paste(unique(nz(meta_df$app_version[is_wod])), collapse = ", "),
    n_duplicates,
    sum(!is.na(meta_df$valid) & !meta_df$valid)),
  stringsAsFactors = FALSE
)

# Wrap long KPI values (the identifier / device lists) at word boundaries so
# they render on several lines instead of forcing a very wide key-figures
# page. tableGrob cells honour embedded newlines.
wrap_text <- function(x, width = 100) {
  vapply(x, function(s) {
    s <- as.character(s)
    if (nchar(s) <= width) return(s)
    words <- strsplit(s, ", ")[[1]]
    lines <- character(0); cur <- ""
    for (w in words) {
      if (nchar(cur) == 0) cur <- w
      else if (nchar(cur) + 2 + nchar(w) <= width) cur <- paste(cur, w, sep = ", ")
      else { lines <- c(lines, cur); cur <- w }
    }
    paste(c(lines, cur), collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}
kpi$Value <- wrap_text(kpi$Value, width = 100)

## --- PDF output (A4 landscape or wider, tableGrob like the other reports) ---
tt <- ttheme_minimal(
  base_size = 8,
  padding   = unit(c(1.5, 2.0), "mm"),
  colhead   = list(fg_params = list(fontface = "bold", hjust = 0.5)),
  core      = list(fg_params = list(hjust = 0, x = 0.03))
)

# Width of the widest line in a column (cells can hold wrapped text with
# embedded newlines after wrap_text).
widest_line <- function(col) {
  s <- as.character(col)
  s[is.na(s)] <- ""
  max(vapply(strsplit(s, "\n", fixed = TRUE),
             function(p) max(nchar(p), 0L), numeric(1)))
}

col_widths <- function(df) {
  cw <- vapply(df, widest_line, numeric(1))
  unit(pmax(cw, 2), "null")
}

draw_table_page <- function(df, title, subtitle = NULL, footnote = NULL,
                            rows_per_page = 20) {
  n_pages <- ceiling(nrow(df) / rows_per_page)
  for (p in seq_len(max(n_pages, 1))) {
    idx <- ((p - 1) * rows_per_page + 1):min(p * rows_per_page, max(nrow(df), 1))
    idx <- idx[idx <= nrow(df)]
    part <- df[idx, , drop = FALSE]

    grid.newpage()
    page <- if (n_pages > 1) sprintf("  (page %d of %d)", p, n_pages) else ""
    grid.text(paste0(title, page),
              x = unit(3, "mm"), y = unit(1, "npc") - unit(6, "mm"),
              just = c("left", "top"),
              gp = gpar(fontsize = 14, fontface = "bold"))
    if (!is.null(subtitle))
      grid.text(subtitle,
                x = unit(3, "mm"), y = unit(1, "npc") - unit(11, "mm"),
                just = c("left", "top"), gp = gpar(fontsize = 9, col = "#6B7280"))
    if (!is.null(footnote))
      grid.text(footnote,
                x = unit(3, "mm"), y = unit(4, "mm"),
                just = c("left", "bottom"), gp = gpar(fontsize = 7, col = "#6B7280"))

    if (nrow(part) > 0) {
      g <- tableGrob(part, rows = NULL, theme = tt)
      g$widths <- col_widths(part)
      pushViewport(viewport(x = unit(3, "mm"), y = unit(8, "mm"),
                            width  = unit(1, "npc") - unit(6, "mm"),
                            height = unit(1, "npc") - unit(22, "mm"),
                            just = c("left", "bottom")))
      grid.draw(g)
      popViewport()
    }
  }
}

## --- page width: wide enough for the widest table ----------------------------
# tableGrob draws the table at the full page width with the columns sized
# proportionally to their character counts. When a table needs more width
# than the page offers, the columns are squeezed and the cell text overlaps.
# Estimate the width each table needs (glyph count x font size + cell
# padding) and grow the page beyond A4 landscape when required.
est_table_width_in <- function(df) {
  cw <- vapply(df, widest_line, numeric(1))
  sum(pmax(cw, 2)) * 8 * 0.55 / 72 +   # text: 8 pt base font, ~0.55 em per glyph
    ncol(df) * 4 / 25.4 +               # cell padding: 2 mm per column side
    6 / 25.4                            # page margins: 3 mm each side
}
page_width_in <- max(11.7, est_table_width_in(kpi),
                     est_table_width_in(rollup), est_table_width_in(detail))
cat(sprintf("PDF page width: %.1f in (%s)\n", page_width_in,
            if (page_width_in > 11.7) "wider than A4 landscape" else "A4 landscape"))

pdf(PDF_PATH, width = page_width_in, height = 8.3, onefile = TRUE)

# --- title page with the key figures ---
grid.newpage()
grid.text("Movement Recordings Overview",
          x = unit(3, "mm"), y = unit(1, "npc") - unit(8, "mm"),
          just = c("left", "top"), gp = gpar(fontsize = 22, fontface = "bold"))
grid.text(paste0("Source: ", API_BASE_URL,
                 "   |   generated ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
          x = unit(3, "mm"), y = unit(1, "npc") - unit(14, "mm"),
          just = c("left", "top"), gp = gpar(fontsize = 9, col = "#6B7280"))
grid.rect(x = unit(3, "mm"), y = unit(1, "npc") - unit(18, "mm"),
          width = unit(1, "npc") - unit(6, "mm"), height = unit(0.8, "mm"),
          just = c("left", "top"), gp = gpar(fill = "#111827", col = NA))

g <- tableGrob(kpi, rows = NULL, theme = tt)
g$widths <- col_widths(kpi)
pushViewport(viewport(x = unit(3, "mm"), y = unit(1, "npc") - unit(24, "mm"),
                      width  = unit(1, "npc") - unit(6, "mm"),
                      height = unit(1, "npc") - unit(30, "mm"),
                      just = c("left", "top")))
grid.draw(g)
popViewport()

# --- rollup: one row per recording id ---
draw_table_page(rollup, "Recordings by recording id",
                subtitle = paste("Sorted by date, newest first.",
                                 "All parts of a recording share their recording id;",
                                 "parts with equal id and part index are duplicates."),
                footnote = paste("The date is the recording start (WODMREC1) or the upload time from the API index (legacy files).",
                                 "Duration is the sum of the per-part durations (last - first sample time). Times are UTC."))

# --- detail: one row per cached file ---
draw_table_page(detail, "All recording parts",
                subtitle = paste("Sorted by date, newest first.",
                                 "Parts of one recording stay together in part order."),
                footnote = paste("The date is the recording start (WODMREC1) or the upload time from the API index (legacy files).",
                                 "OK = HeaderSize + FrameCount x FrameSize equals file size and FrameSize matches the body layout;",
                                 "* = part carries the last-part flag; - = not available.",
                                 "Only file headers were read, no movement data was evaluated."))

invisible(dev.off())

cat("PDF overview written to", PDF_PATH, "\n")

# ---------------------------------------------------------------------------
# Step 4: playback of WODMREC1 recordings (interactive 3D HTML animation)
# ---------------------------------------------------------------------------
# Only the documented WODMREC1 format is played back, and only the Meta Quest
# body layout (BodySource 1). Joint positions are converted from tracking
# space to world space with the frame's TrackingToWorld transform, so head,
# hands and body share one coordinate system. Every recording (all parts
# combined) becomes a self-contained HTML file with a play button, a frame
# scrubber and a freely rotatable 3D camera.

library(plotly)

PLAYBACK_RECORDING_IDS <- NULL  # recording ids (full or first 8 chars); NULL = all WODMREC1
PLAYBACK_DIR  <- file.path("movement-recordings", "playback")
PLAYBACK_FPS  <- 30             # playback rate; frames are decimated from the 90 Hz samples

dir.create(PLAYBACK_DIR, recursive = TRUE, showWarnings = FALSE)

# The flag constants, the joint table, the frame reader and the
# recording combiner live in mrec-io.R.

group_colors <- c(Head = "#F59E0B", Torso = "#374151", Left = "#3B82F6",
                  Right = "#EF4444", Untracked = "#D1D5DB")

## --- build the animated plotly figure for one recording ----------------------
build_playback_plot <- function(rec_rows, frames) {
  n  <- length(frames$sample_time)
  rc <- dim(frames$jpos)[2]

  # decimate the ~90 Hz samples down to the playback rate
  step <- max(1, round(90 / PLAYBACK_FPS))
  kept <- sort(unique(c(seq.int(1, n, by = step), n)))
  nk   <- length(kept)

  t_rel       <- frames$sample_time - frames$sample_time[1]
  start_utc_s <- min(rec_rows$start_utc_ms, na.rm = TRUE) / 1000

  n_edges     <- sum(!is.na(wod_joint_parent))
  edge_parent <- wod_joint_parent[!is.na(wod_joint_parent)]
  edge_child  <- which(!is.na(wod_joint_parent))
  fids        <- sprintf("%05d", seq_len(nk))

  m_cap <- nk * (rc + 3)               # rc joints + head + up to 2 hands per frame
  m_frame <- character(m_cap); m_x <- numeric(m_cap); m_y <- numeric(m_cap)
  m_z <- numeric(m_cap); m_group <- character(m_cap); m_label <- character(m_cap)
  mi <- 1L
  b_cap <- nk * (n_edges * 3)
  b_frame <- character(b_cap); b_x <- numeric(b_cap); b_y <- numeric(b_cap); b_z <- numeric(b_cap)
  bi <- 1L

  for (k in seq_len(nk)) {
    f   <- kept[k]
    fid <- sprintf("%05d", k)
    clock <- format(as.POSIXct(start_utc_s + t_rel[f], origin = "1970-01-01", tz = "UTC"),
                    "%H:%M:%S")
    time_tag <- sprintf("t = %.2f s | %s UTC", t_rel[f], clock)
    # draw the skeleton only while the body state is present and active -
    # an inactive state means the joint block holds zeros (file-type.md)
    body_ok  <- bitwAnd(frames$fr_flags[f], FLAG_BODY_PRESENT) > 0 &&
                bitwAnd(frames$fr_flags[f], FLAG_BODY_ACTIVE) > 0

    if (body_ok) {
      R <- quat_to_rotmat(frames$t2w[f, 1:4])
      P <- matrix(frames$jpos[f, , ], nrow = rc, ncol = 3)
      W <- P %*% t(R) + matrix(frames$t2w[f, 5:7], nrow = rc, ncol = 3, byrow = TRUE)
      tracked <- bitwAnd(as.integer(frames$jflags[f, ]), JOINT_POS_TRACKED) > 0
      for (e in seq_len(n_edges)) {
        pe <- edge_parent[e]; ce <- edge_child[e]
        b_frame[bi] <- fid; b_x[bi] <- W[pe, 1]; b_y[bi] <- W[pe, 2]; b_z[bi] <- W[pe, 3]; bi <- bi + 1L
        b_frame[bi] <- fid; b_x[bi] <- W[ce, 1]; b_y[bi] <- W[ce, 2]; b_z[bi] <- W[ce, 3]; bi <- bi + 1L
        b_frame[bi] <- fid; b_x[bi] <- NA;       b_y[bi] <- NA;       b_z[bi] <- NA;       bi <- bi + 1L
      }
    } else {
      W <- matrix(NA_real_, rc, 3)
      tracked <- rep(FALSE, rc)
    }

    for (j in seq_len(rc)) {
      m_frame[mi] <- fid
      m_x[mi] <- W[j, 1]; m_y[mi] <- W[j, 2]; m_z[mi] <- W[j, 3]
      m_group[mi] <- if (tracked[j]) wod_joint_group[j] else "Untracked"
      m_label[mi] <- paste(wod_joint_names[j], "|", time_tag)
      mi <- mi + 1L
    }

    m_frame[mi] <- fid
    m_x[mi] <- frames$head[f, 5]; m_y[mi] <- frames$head[f, 6]; m_z[mi] <- frames$head[f, 7]
    m_group[mi] <- "Head"; m_label[mi] <- paste("Head / HMD (world) |", time_tag)
    mi <- mi + 1L

    if (bitwAnd(frames$fr_flags[f], FLAG_LEFT_TRACKED) > 0) {
      m_frame[mi] <- fid
      m_x[mi] <- frames$left_hand[f, 5]; m_y[mi] <- frames$left_hand[f, 6]; m_z[mi] <- frames$left_hand[f, 7]
      m_group[mi] <- "Left"; m_label[mi] <- paste("Left hand / controller (world) |", time_tag)
      mi <- mi + 1L
    }
    if (bitwAnd(frames$fr_flags[f], FLAG_RIGHT_TRACKED) > 0) {
      m_frame[mi] <- fid
      m_x[mi] <- frames$right_hand[f, 5]; m_y[mi] <- frames$right_hand[f, 6]; m_z[mi] <- frames$right_hand[f, 7]
      m_group[mi] <- "Right"; m_label[mi] <- paste("Right hand / controller (world) |", time_tag)
      mi <- mi + 1L
    }
  }

  markers <- data.frame(frame_id = m_frame[seq_len(mi - 1L)],
                        x = m_x[seq_len(mi - 1L)], y = m_y[seq_len(mi - 1L)],
                        z = m_z[seq_len(mi - 1L)],
                        group = factor(m_group[seq_len(mi - 1L)], levels = names(group_colors)),
                        label = m_label[seq_len(mi - 1L)],
                        stringsAsFactors = FALSE)
  bones <- data.frame(frame_id = b_frame[seq_len(bi - 1L)],
                      x = b_x[seq_len(bi - 1L)], y = b_y[seq_len(bi - 1L)],
                      z = b_z[seq_len(bi - 1L)],
                      stringsAsFactors = FALSE)

  # fixed axis ranges with equal spans, so proportions are true and stable
  pad <- 25
  xr <- range(markers$x, na.rm = TRUE) + c(-pad, pad)
  yr <- range(markers$y, na.rm = TRUE) + c(-pad, pad)
  zr <- range(markers$z, na.rm = TRUE) + c(-pad, pad)
  span <- max(diff(xr), diff(yr), diff(zr))
  ctr  <- function(r) c(mean(r) - span / 2, mean(r) + span / 2)
  xr <- ctr(xr); yr <- ctr(yr); zr <- ctr(zr)

  # page title plus a metadata panel with everything worth knowing about
  # this recording (drawn as a plotly annotation, top-left of the page)
  or_blank <- function(v, fallback = "(not logged in)")
    if (is.na(v) || !nzchar(v)) fallback else v

  parts_idx  <- sort(rec_rows$part_index[!duplicated(rec_rows$part_index)])
  parts_txt  <- if (length(parts_idx) == 1)
    sprintf("1 part (p%03d)", parts_idx) else
    sprintf("%d parts (p%03d-p%03d)", length(parts_idx),
            min(parts_idx), max(parts_idx))
  last_row   <- rec_rows[which.max(rec_rows$part_index), ]
  complete_txt <- if (isTRUE(last_row$is_last_part))
    "complete" else "no last-part flag (recording may be incomplete)"

  overall_rate <- if (max(t_rel, na.rm = TRUE) > 0) (n - 1) / max(t_rel, na.rm = TRUE) else NA_real_
  start_txt <- format(as.POSIXct(start_utc_s, origin = "1970-01-01", tz = "UTC"),
                      "%Y-%m-%d %H:%M:%S UTC")

  meta_lines <- c(
    sprintf("Recording id: %s", rec_rows$recording_id[1]),
    sprintf("Identifier: %s", or_blank(rec_rows$identifier[1], "-")),
    sprintf("Player: %s  |  Platform: %s",
            or_blank(rec_rows$player_uuid[1]), or_blank(rec_rows$platform_id[1])),
    sprintf("Device: %s  |  App version: %s",
            or_blank(rec_rows$device[1], "-"), or_blank(rec_rows$app_version[1], "-")),
    sprintf("Body: %s", or_blank(rec_rows$body_label[1], "-")),
    sprintf("Start: %s  |  Duration: %.2f s", start_txt, max(t_rel, na.rm = TRUE)),
    sprintf("Frames: %d @ %.1f Hz (requested %d Hz, display reported %.1f-%.1f Hz)",
            n, overall_rate, round(rec_rows$requested_rate[1]),
            min(rec_rows$rate_min, na.rm = TRUE), max(rec_rows$rate_max, na.rm = TRUE)),
    sprintf("Parts: %s, %s", parts_txt, complete_txt),
    sprintf("Playing %d of %d frames at %d fps", nk, n, PLAYBACK_FPS),
    "Positions in cm (X fwd, Y right, Z up); grey joints are not tracked")

  title_text <- sprintf("%s | recording %s", rec_rows$identifier[1],
                       substr(rec_rows$recording_id[1], 1, 8))

  # Base figure: one trace per body region plus one for the bones, drawn from
  # the first kept frame. The animation frames are attached manually below -
  # always six entries in a fixed trace order - so every frame stays in sync
  # with the base traces no matter which groups are visible in it.
  gnames <- names(group_colors)
  first_of <- function(g) {
    d <- markers[markers$frame_id == fids[1] & markers$group == g, , drop = FALSE]
    if (nrow(d) == 0) {
      d <- data.frame(frame_id = fids[1], x = NA_real_, y = NA_real_,
                      z = NA_real_, group = g, label = "", stringsAsFactors = FALSE)
    }
    d
  }
  base_bones <- bones[bones$frame_id == fids[1], , drop = FALSE]
  if (nrow(base_bones) == 0) {
    base_bones <- data.frame(frame_id = fids[1], x = NA_real_,
                             y = NA_real_, z = NA_real_, stringsAsFactors = FALSE)
  }

  fig <- plot_ly()
  for (g in gnames) {
    d <- first_of(g)
    fig <- add_trace(fig, data = d, x = ~x, y = ~y, z = ~z,
                     type = "scatter3d", mode = "markers", name = g,
                     marker = list(size = 4, opacity = 0.95,
                                   color = I(group_colors[[g]])),
                     text = ~label, hoverinfo = "text", inherit = FALSE)
  }
  fig <- add_trace(fig, data = base_bones, x = ~x, y = ~y, z = ~z,
                   type = "scatter3d", mode = "lines", name = "bones",
                   line = list(width = 7, color = I("#9CA3AF")),
                   hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)

  fig <- layout(fig,
                title = list(text = title_text, font = list(size = 15)),
                annotations = list(list(
                  text = paste(meta_lines, collapse = "<br>"),
                  x = 0.01, y = 0.99, xref = "paper", yref = "paper",
                  xanchor = "left", yanchor = "top", showarrow = FALSE,
                  align = "left",
                  bgcolor = "rgba(249,250,251,0.85)",
                  bordercolor = "#D1D5DB", borderwidth = 1, borderpad = 6,
                  font = list(size = 11, color = "#111827")
                )),
                scene = list(
                  xaxis = list(title = "X fwd (cm)", range = xr),
                  yaxis = list(title = "Y right (cm)", range = yr),
                  zaxis = list(title = "Z up (cm)", range = zr),
                  aspectmode = "manual",
                  aspectratio = list(x = 1, y = 1, z = 1),
                  camera = list(eye = list(x = 1.6, y = 1.6, z = 0.8))
                ))

  pb <- plotly_build(fig)

  # One animation frame per kept sample: six partial trace updates, always in
  # the order Head, Torso, Left, Right, Untracked, bones.
  pb$x$frames <- lapply(seq_along(fids), function(i) {
    fid <- fids[i]
    entries <- vector("list", length(gnames) + 1L)
    for (gi in seq_along(gnames)) {
      d <- markers[markers$frame_id == fid & markers$group == gnames[gi], , drop = FALSE]
      entries[[gi]] <- list(x = d$x, y = d$y, z = d$z, text = d$label)
    }
    d <- bones[bones$frame_id == fid, , drop = FALSE]
    entries[[length(gnames) + 1L]] <- list(x = d$x, y = d$y, z = d$z)
    list(name = fid, data = entries, traces = 0:length(gnames))
  })

  # Play button and frame slider, built with plotly's own animation machinery
  # (public animation_opts plus the internal suppliers it feeds).
  # redraw = TRUE is required: scatter3d is a WebGL trace and ignores
  # incremental updates, so redraw = FALSE leaves the 3D viewport static.
  pb <- animation_opts(pb, frame = round(1000 / PLAYBACK_FPS),
                       transition = 0, redraw = TRUE)
  pb <- plotly:::animation_slider_supply(pb, currentvalue = list(prefix = "frame "))
  pb <- plotly:::animation_button_supply(pb)
  pb
}

## --- readable output file names ----------------------------------------------
# The playback files are named <identifier>_<recording start UTC>.html (e.g.
# grips_2026-12-17_11-04-24.html) instead of the raw recording id, so they
# can be told apart at a glance. The names for ALL WODMREC1 recordings are
# computed up front: if two recordings share identifier and start second,
# every colliding name gets the short recording id appended - deterministic
# no matter which subset PLAYBACK_RECORDING_IDS selects.
playback_base_name <- function(rec_rows, rid) {
  ident <- rec_rows$identifier[1]
  if (is.na(ident) || !nzchar(ident)) ident <- "unknown"
  ident <- gsub("[^A-Za-z0-9._-]+", "_", ident)   # keep it filesystem-safe
  start_ms <- suppressWarnings(min(rec_rows$start_utc_ms, na.rm = TRUE))
  if (is.finite(start_ms))
    sprintf("%s_%s", ident,
            format(as.POSIXct(start_ms / 1000, origin = "1970-01-01", tz = "UTC"),
                   "%Y-%m-%d_%H-%M-%S"))
  else
    paste0(ident, "_unknown-start")
}

all_wod_ids <- unique(meta_df$recording_id[is_wod])
all_wod_ids <- all_wod_ids[!is.na(all_wod_ids)]
playback_names <- vapply(all_wod_ids, function(r)
  playback_base_name(meta_df[is_wod & meta_df$recording_id == r, ], r),
  character(1))
for (nm in unique(playback_names[duplicated(playback_names)])) {
  for (r in all_wod_ids[playback_names == nm])
    playback_names[[r]] <- paste0(playback_names[[r]], "_", substr(r, 1, 8))
}

## --- generate one HTML player per selected recording -------------------------
cat("\nBuilding playback animations ...\n")

wod_ids <- unique(meta_df$recording_id[is_wod])
if (!is.null(PLAYBACK_RECORDING_IDS)) {
  wod_ids <- wod_ids[wod_ids %in% PLAYBACK_RECORDING_IDS |
                     substr(wod_ids, 1, 8) %in% PLAYBACK_RECORDING_IDS]
}

if (length(wod_ids) == 0) {
  cat("No WODMREC1 recordings selected for playback.\n")
} else for (rid in wod_ids) {
  rec_rows <- meta_df[is_wod & meta_df$recording_id == rid, ]

  frames <- combine_recording_frames(rec_rows, CACHE_DIR)
  if (is.null(frames)) {
    cat(sprintf("  %s: no playable parts (Meta body layout required)\n",
                substr(rid, 1, 8)))
    next
  }

  # readable file name instead of the raw recording id (see above)
  base_name <- unname(playback_names[[rid]])
  out_file  <- file.path(PLAYBACK_DIR, paste0(base_name, ".html"))

  # a previous run may have written the playback under the recording id -
  # remove it so the folder does not accumulate both naming schemes
  old_file <- file.path(PLAYBACK_DIR, paste0(rid, ".html"))
  if (file.exists(old_file)) unlink(old_file)

  widget  <- build_playback_plot(rec_rows, frames)
  htmlwidgets::saveWidget(widget, out_file, selfcontained = TRUE,
                          title = sprintf("Movement recording playback - %s", base_name))
  # saveWidget leaves the temporary lib directory behind even when everything
  # was embedded - remove it so the playback folder stays clean
  lib_dir <- sub("\\.html$", "_files", out_file)
  if (dir.exists(lib_dir)) unlink(lib_dir, recursive = TRUE)
  cat(sprintf("  %s: %d frames -> %s\n", base_name,
              length(frames$sample_time), basename(out_file)))
}
