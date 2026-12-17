# export-movement-recordings.R
#
# Exports the cached WODMREC1 movement recordings as tidy CSV for analysis.
# The binary format is documented in movement-recordings/file-type.md; the
# shared readers live in movement-recordings/mrec-io.R.
#
# Output in movement-recordings/csv/:
#   recordings.csv       one row per recording (metadata)
#   frames.csv           one row per sample (timing, flags, head, hands, tracking origin)
#   joints.csv           one row per sample x joint (raw + world positions, orientations, flags)
#   joints_reference.csv joint index -> name, region, parent
#   README.md            data dictionary (units, axes, flag semantics)
#
# Only the documented WODMREC1 format with the Meta body layout is exported;
# legacy files (undocumented format) are skipped.
#
# Usage: Rscript movement-recordings/export-movement-recordings.R
# (run from the project root; requires the cache filled by evaluate-recordings.R)

RECORDING_IDS <- NULL  # recording ids (full or first 8 chars); NULL = all
CACHE_DIR  <- file.path("movement-recordings", "cache")
EXPORT_DIR <- file.path("movement-recordings", "csv")

dir.create(EXPORT_DIR, recursive = TRUE, showWarnings = FALSE)

# --- shared format code (header parsers, frame reader, joint table) ---------
mrec_io <- file.path("movement-recordings", "mrec-io.R")
if (!file.exists(mrec_io)) mrec_io <- "mrec-io.R"   # run from inside movement-recordings/
source(mrec_io, encoding = "UTF-8")

library(data.table)   # fwrite

# ISO-8601 UTC timestamps with millisecond resolution
ts_utc <- function(sec) {
  format(as.POSIXct(sec, origin = "1970-01-01", tz = "UTC"),
         "%Y-%m-%dT%H:%M:%OS3")
}

# ---------------------------------------------------------------------------
# Step 1: scan the cache for WODMREC1 parts
# ---------------------------------------------------------------------------
cat("Scanning cache", CACHE_DIR, "...\n")

cached_files <- list.files(CACHE_DIR, pattern = "\\.bin$", full.names = TRUE)
if (!length(cached_files)) stop("No cached recordings found.")

part_rows <- list()
for (path in cached_files) {
  h <- tryCatch(parse_wodmrec1_header(path), error = function(e) NULL)
  if (is.null(h)) next
  part_rows[[length(part_rows) + 1]] <- data.frame(
    file          = basename(path),
    recording_id  = h$recording_id,
    identifier    = h$identifier,
    player_uuid   = h$player_uuid,
    platform_id   = h$platform_id,
    device        = h$device,
    app_version   = h$app_version,
    format_version = h$format_version,
    body_source   = h$body_source,
    body_label    = h$body_label,
    part_index    = as.integer(h$part_index),
    is_last_part  = h$is_last_part,
    part_frames   = as.integer(h$frames),
    start_utc_ms  = h$start_utc_ms,
    requested_rate = h$requested_rate,
    rate_min      = h$rate_min,
    rate_avg      = h$rate_avg,
    rate_max      = h$rate_max,
    valid         = h$valid,
    stringsAsFactors = FALSE)
}
if (!length(part_rows)) stop("No WODMREC1 recordings in the cache.")

parts_df <- do.call(rbind, part_rows)
# a part can reach the server more than once (see file-type.md)
parts_df <- parts_df[!duplicated(paste(parts_df$recording_id,
                                       parts_df$part_index)), , drop = FALSE]
cat(sprintf("Found %d parts of %d recordings.\n",
            nrow(parts_df), length(unique(parts_df$recording_id))))

rec_ids <- unique(parts_df$recording_id)
if (!is.null(RECORDING_IDS)) {
  rec_ids <- rec_ids[rec_ids %in% RECORDING_IDS |
                     substr(rec_ids, 1, 8) %in% RECORDING_IDS]
}
if (!length(rec_ids)) stop("No recordings selected (check RECORDING_IDS).")

# newest recordings first, matching the PDF overview
rec_start <- vapply(rec_ids, function(rid)
  suppressWarnings(min(parts_df$start_utc_ms[parts_df$recording_id == rid],
                       na.rm = TRUE)), numeric(1))
rec_ids <- rec_ids[order(-rec_start)]

# ---------------------------------------------------------------------------
# Step 2: read every recording and build the tables
# ---------------------------------------------------------------------------
rec_tbl <- list(); frame_tbl <- list(); joint_tbl <- list()

for (rid in rec_ids) {
  rec_parts <- parts_df[parts_df$recording_id == rid, , drop = FALSE]
  rec_parts <- rec_parts[order(rec_parts$part_index), , drop = FALSE]

  frames <- combine_recording_frames(rec_parts, CACHE_DIR)
  if (is.null(frames)) {
    cat(sprintf("  %s: skipped (no parts with the Meta body layout)\n",
                substr(rid, 1, 8)))
    next
  }
  n  <- length(frames$sample_time)
  rc <- dim(frames$jpos)[2]
  t_rel <- frames$sample_time - frames$sample_time[1]
  start_utc_s <- suppressWarnings(min(rec_parts$start_utc_ms, na.rm = TRUE)) / 1000
  dur <- max(t_rel, na.rm = TRUE)

  ## --- frames.csv rows ------------------------------------------------------
  l_tr <- bitwAnd(frames$fr_flags, FLAG_LEFT_TRACKED) > 0
  r_tr <- bitwAnd(frames$fr_flags, FLAG_RIGHT_TRACKED) > 0
  hand_cols <- function(prefix, m, tracked) {
    out <- list()
    for (k in seq_len(7)) out[[k]] <- ifelse(tracked, m[, k], NA_real_)
    names(out) <- sprintf("%s_%s", prefix,
                          c("qx", "qy", "qz", "qw", "x", "y", "z"))
    out
  }
  fr <- data.frame(
    recording_id = rid,
    sample_index = seq_len(n),
    part_index   = frames$part_index,
    sample_time_s = frames$sample_time,           # clock reading, arbitrary zero
    time_rel_s   = t_rel,                        # seconds since the first sample
    timestamp_utc = ts_utc(start_utc_s + t_rel), # calendar time (file-type.md)
    engine_frame = frames$frame_num,
    flags_raw    = frames$fr_flags,
    head_tracked      = bitwAnd(frames$fr_flags, FLAG_HEAD_TRACKED) > 0,
    left_hand_tracked  = l_tr,
    right_hand_tracked = r_tr,
    body_present = bitwAnd(frames$fr_flags, FLAG_BODY_PRESENT) > 0,
    body_active  = bitwAnd(frames$fr_flags, FLAG_BODY_ACTIVE) > 0,
    body_confidence     = frames$body_conf,
    body_time_s        = frames$body_time,
    body_skeleton_changed = frames$body_changed,
    body_state_active  = frames$body_state_active,
    head_qx = frames$head[, 1], head_qy = frames$head[, 2],
    head_qz = frames$head[, 3], head_qw = frames$head[, 4],
    head_x  = frames$head[, 5], head_y  = frames$head[, 6], head_z = frames$head[, 7],
    stringsAsFactors = FALSE)
  fr <- cbind(fr, as.data.frame(hand_cols("left_hand",  frames$left_hand,  l_tr)))
  fr <- cbind(fr, as.data.frame(hand_cols("right_hand", frames$right_hand, r_tr)))
  fr <- cbind(fr, as.data.frame(hand_cols("t2w", frames$t2w, rep(TRUE, n))))
  frame_tbl[[length(frame_tbl) + 1]] <- fr

  ## --- joints.csv rows ------------------------------------------------------
  # world positions: rotate by TrackingToWorld and add its position, so head,
  # hands and body share one coordinate system (see file-type.md)
  wpos <- array(NA_real_, c(n, rc, 3))
  for (f in seq_len(n)) {
    R <- quat_to_rotmat(frames$t2w[f, 1:4])
    P <- matrix(frames$jpos[f, , ], nrow = rc, ncol = 3)
    wpos[f, , ] <- P %*% t(R) +
      matrix(frames$t2w[f, 5:7], nrow = rc, ncol = 3, byrow = TRUE)
  }
  by_frame <- function(m) as.vector(t(m))   # frame-major flattening of [frame, joint]
  jf <- as.integer(by_frame(frames$jflags))
  jt <- data.frame(
    recording_id = rid,
    sample_index = rep(seq_len(n), each = rc),
    joint_index  = rep(seq_len(rc) - 1L, times = n),   # EOculusXRBoneID order
    joint_name   = rep(wod_joint_names, times = n),
    region       = rep(wod_joint_group, times = n),
    pos_x = by_frame(frames$jpos[, , 1]),               # tracking space, cm
    pos_y = by_frame(frames$jpos[, , 2]),
    pos_z = by_frame(frames$jpos[, , 3]),
    quat_x = by_frame(frames$jquat[, , 1]),             # orientation, x y z w
    quat_y = by_frame(frames$jquat[, , 2]),
    quat_z = by_frame(frames$jquat[, , 3]),
    quat_w = by_frame(frames$jquat[, , 4]),
    location_flags  = jf,
    orientation_valid   = bitwAnd(jf, 1L) > 0,
    position_valid      = bitwAnd(jf, 2L) > 0,
    orientation_tracked = bitwAnd(jf, 4L) > 0,
    position_tracked    = bitwAnd(jf, 8L) > 0,
    world_x = by_frame(wpos[, , 1]),                     # world space, cm
    world_y = by_frame(wpos[, , 2]),
    world_z = by_frame(wpos[, , 3]),
    stringsAsFactors = FALSE)
  joint_tbl[[length(joint_tbl) + 1]] <- jt

  ## --- recordings.csv row ---------------------------------------------------
  rec_tbl[[length(rec_tbl) + 1]] <- data.frame(
    recording_id  = rid,
    identifier    = rec_parts$identifier[1],
    player_uuid   = rec_parts$player_uuid[1],
    platform_id   = rec_parts$platform_id[1],
    device        = rec_parts$device[1],
    app_version   = rec_parts$app_version[1],
    format_version = rec_parts$format_version[1],
    body_source   = rec_parts$body_source[1],
    body_label    = rec_parts$body_label[1],
    part_count    = nrow(rec_parts),
    part_files    = paste(rec_parts$file, collapse = ";"),
    frames_total  = n,
    duration_s    = dur,
    sample_rate_hz = if (dur > 0) (n - 1) / dur else NA_real_,
    requested_rate_hz = rec_parts$requested_rate[1],
    measured_rate_min_hz = suppressWarnings(min(rec_parts$rate_min, na.rm = TRUE)),
    measured_rate_max_hz = suppressWarnings(max(rec_parts$rate_max, na.rm = TRUE)),
    measured_rate_avg_hz = suppressWarnings(mean(rec_parts$rate_avg, na.rm = TRUE)),
    start_utc   = ts_utc(start_utc_s),
    is_complete = isTRUE(rec_parts$is_last_part[which.max(rec_parts$part_index)]),
    all_parts_valid = all(rec_parts$valid),
    stringsAsFactors = FALSE)

  cat(sprintf("  %s: %4d parts, %5d frames, %7d joint rows\n",
              substr(rid, 1, 8), nrow(rec_parts), n, nrow(jt)))
}

recordings_out <- do.call(rbind, rec_tbl)
frames_out     <- do.call(rbind, frame_tbl)
joints_out     <- do.call(rbind, joint_tbl)

# ---------------------------------------------------------------------------
# Step 3: write the CSV files and the data dictionary
# ---------------------------------------------------------------------------
cat("\nWriting CSV files to", EXPORT_DIR, "...\n")

data.table::fwrite(recordings_out, file.path(EXPORT_DIR, "recordings.csv"))
data.table::fwrite(frames_out,     file.path(EXPORT_DIR, "frames.csv"))
data.table::fwrite(joints_out,     file.path(EXPORT_DIR, "joints.csv"))

joint_reference <- data.frame(
  joint_index = seq_along(wod_joint_names) - 1L,
  joint_name  = wod_joint_names,
  region      = wod_joint_group,
  parent_index = ifelse(is.na(wod_joint_parent), NA_integer_,
                       wod_joint_parent - 1L),
  stringsAsFactors = FALSE)
data.table::fwrite(joint_reference, file.path(EXPORT_DIR, "joints_reference.csv"))

readme <- c(
  "# Movement recordings - CSV export",
  "",
  sprintf("Generated %s by export-movement-recordings.R from the",
          format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%d %H:%M:%S UTC")),
  "WODMREC1 recordings cached in ../cache/ (source: fitnesscloud.eu).",
  "The binary format is documented in ../file-type.md.",
  "",
  "Only recordings with the Meta Quest body layout (BodySource 1, 84 joints)",
  "are exported. Parts of one recording are joined in part order; a part",
  "that reached the server twice is included once. Legacy files (an older,",
  "undocumented format) are not exported.",
  "",
  "## Units and coordinates",
  "",
  "- Positions are in centimetres.",
  "- Axes follow the Unreal engine convention: X forward, Y right, Z up",
  "  (left-handed).",
  "- Rotations are quaternions in (x, y, z, w) order.",
  "- The `pos_*` columns in joints.csv are raw joint positions in the",
  "  headset's tracking space, exactly as recorded.",
  "- The `world_*` columns are the same positions transformed into world",
  "  space with the frame's TrackingToWorld (world = R * pos + t), so they",
  "  line up with the head and hand positions in frames.csv.",
  "- Head, left hand, right hand and TrackingToWorld (columns `head_*`,",
  "  `left_hand_*`, `right_hand_*`, `t2w_*` in frames.csv) are recorded in",
  "  world space directly. Hand columns are NA in samples where the hand",
  "  was not tracked.",
  "",
  "## Time columns (frames.csv)",
  "",
  "- `sample_time_s`: the headset's sample clock in seconds. Its zero point",
  "  is arbitrary and not a date; the clock continues across parts.",
  "- `time_rel_s`: seconds since the first sample of the recording.",
  "- `timestamp_utc`: calendar time, ISO-8601 with millisecond resolution.",
  "  Recording start (UTC) + time_rel_s, per file-type.md.",
  "- `engine_frame`: the engine frame counter. It should increase by 1 per",
  "  sample; a larger jump means frames were dropped in between.",
  "",
  "## Tracked / untracked data",
  "",
  "- frames.csv flags: `head_tracked`, `left_hand_tracked`,",
  "  `right_hand_tracked` and `body_present` / `body_active` (decoded from",
  "  the raw frame `flags_raw`; bit values 1, 2, 4, 8, 16).",
  "- joints.csv: `orientation_valid`, `position_valid`,",
  "  `orientation_tracked` and `position_tracked` decode the raw",
  "  `location_flags` of every joint record (bit values 1, 2, 4, 8).",
  "- IMPORTANT: rows with position_tracked = FALSE, or samples with",
  "  body_present/body_active = FALSE, are not real poses - the raw fields",
  "  contain whatever the headset delivered (e.g. all zeros while the body",
  "  state is not active). Filter on these columns before analysing",
  "  movement.",
  "- Body state (frames.csv): `body_confidence` (0 to 1), `body_time_s`",
  "  (the body pose's time on the headset's clock - repeated values mean",
  "  the pose was not updated between samples), `body_skeleton_changed`",
  "  and `body_state_active`.",
  "",
  "## Files",
  "",
  "- recordings.csv - one row per recording: ids, player, device, app",
  "  version, body layout, parts (files), frame count, duration, sample",
  "  rate, requested and measured display rates, start time (UTC),",
  "  completeness (last-part flag) and header validity.",
  "- frames.csv - one row per sample (about 90 per second): timing, flags,",
  "  body state, and the head / hand / TrackingToWorld transforms.",
  "- joints.csv - one row per sample and joint (84 rows per sample):",
  "  joint index, name, region, raw tracking-space position and",
  "  orientation, location flags and the world-space position.",
  "- joints_reference.csv - joint_index (0-83, EOculusXRBoneID order),",
  "  joint name, body region and parent joint index (NA for the root).",
  "",
  "## Joining",
  "",
  "- frames.csv and joints.csv join on (recording_id, sample_index).",
  "- joints.csv joins to joints_reference.csv on joint_index.",
  "- recordings.csv joins to both on recording_id.")
writeLines(readme, file.path(EXPORT_DIR, "README.md"))

cat(sprintf("  recordings.csv       %5d rows\n", nrow(recordings_out)))
cat(sprintf("  frames.csv           %5d rows\n", nrow(frames_out)))
cat(sprintf("  joints.csv           %5d rows\n", nrow(joints_out)))
for (f in c("recordings.csv", "frames.csv", "joints.csv", "joints_reference.csv")) {
  fp <- file.path(EXPORT_DIR, f)
  cat(sprintf("  %-20s %.1f MB\n", f, file.size(fp) / 2^20))
}
cat("Export complete.\n")
