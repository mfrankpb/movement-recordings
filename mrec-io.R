# mrec-io.R
#
# Shared I/O module for the WODMREC1 movement recordings. The binary format
# is documented in movement-recordings/file-type.md.
#
# Sourced by evaluate-recordings.R and export-movement-recordings.R.
# Contains only function and constant definitions - no side effects.

## --- little-endian readers (offsets are 0-based) ---------------------------
slice  <- function(raw, off, n) raw[(off + 1):(off + n)]
u32_at <- function(raw, off) {           # R's readBin cannot read uint32
  v <- readBin(slice(raw, off, 4), "integer", size = 4, endian = "little")
  if (is.na(v)) NA_real_ else (v + 2^32) %% 2^32
}
i32_at <- function(raw, off) readBin(slice(raw, off, 4), "integer", size = 4, endian = "little")
f32_at <- function(raw, off) readBin(slice(raw, off, 4), "double",   size = 4, endian = "little")
f64_at <- function(raw, off) readBin(slice(raw, off, 8), "double",   size = 8, endian = "little")
u64_at <- function(raw, off) u32_at(raw, off) + u32_at(raw, off + 4) * 2^32  # exact in doubles

read_lp_string <- function(raw, off) {
  # int32 byte length followed by that many UTF-8 bytes, no terminator
  len <- i32_at(raw, off)
  if (len < 0 || off + 4 + len > length(raw)) {
    return(list(value = NA_character_, nxt = length(raw)))
  }
  value <- if (len == 0) "" else enc2utf8(rawToChar(slice(raw, off + 4, len)))
  list(value = value, nxt = off + 4 + len)
}

## --- WODMREC1 header parser (see movement-recordings/file-type.md) ---------
parse_wodmrec1_header <- function(path) {
  con <- file(path, "rb"); on.exit(close(con))
  hdr <- readBin(con, "raw", n = 88)
  if (length(hdr) < 88) return(NULL)
  if (!identical(rawToChar(hdr[1:8]), "WODMREC1")) return(NULL)

  format_version  <- u32_at(hdr, 8)
  header_size     <- u32_at(hdr, 12)
  frame_size      <- u32_at(hdr, 16)
  body_source     <- u32_at(hdr, 20)
  body_record_cnt <- i32_at(hdr, 24)
  body_record_sz  <- i32_at(hdr, 28)
  body_state_sz   <- i32_at(hdr, 32)
  frame_count     <- i32_at(hdr, 36)
  part_index      <- i32_at(hdr, 40)
  part_flags      <- u32_at(hdr, 44)
  start_utc_ms    <- u64_at(hdr, 48)
  first_sample    <- f64_at(hdr, 56)
  last_sample     <- f64_at(hdr, 64)
  requested_rate  <- f32_at(hdr, 72)
  rate_min        <- f32_at(hdr, 76)
  rate_max        <- f32_at(hdr, 80)
  rate_avg        <- f32_at(hdr, 84)

  if (header_size < 88 || header_size > 1e6) return(NULL)

  # six length-prefixed strings directly after the fixed header
  sraw <- readBin(con, "raw", n = header_size - 88)
  strings <- list(); off <- 0
  for (nm in c("identifier", "recording_id", "player_uuid",
               "platform_id", "device", "app_version")) {
    s <- read_lp_string(sraw, off)
    strings[[nm]] <- s$value
    off <- s$nxt
  }

  # size checks from file-type.md
  frame_layout_ok <- frame_size == 132 + body_state_sz + body_record_cnt * body_record_sz
  size_ok <- (header_size + frame_count * frame_size) == file.size(path)
  dur <- last_sample - first_sample

  list(
    format = "WODMREC1",
    format_version = format_version,
    header_size = header_size,
    frame_size = frame_size,
    body_record_cnt = body_record_cnt,
    body_record_sz = body_record_sz,
    body_state_sz = body_state_sz,
    identifier = strings$identifier,
    recording_id = strings$recording_id,
    player_uuid = strings$player_uuid,
    platform_id = strings$platform_id,
    device = strings$device,
    app_version = strings$app_version,
    body_source = body_source,
    body_label = switch(as.character(body_source),
                        "0" = "none",
                        "1" = sprintf("Meta, %d joints", body_record_cnt),
                        "2" = sprintf("PICO, %d roles", body_record_cnt),
                        "?"),
    frames = frame_count,
    part_index = part_index,
    is_last_part = bitwAnd(as.integer(part_flags), 1L) > 0,
    start_utc_ms = start_utc_ms,
    duration_s = dur,
    sample_rate_hz = if (is.finite(dur) && dur > 0) (frame_count - 1) / dur else NA_real_,
    requested_rate = requested_rate,
    rate_min = rate_min, rate_max = rate_max, rate_avg = rate_avg,
    valid = isTRUE(frame_layout_ok) && isTRUE(size_ok)
  )
}

## --- legacy header parser (undocumented older format) ----------------------
## Layout as found in the Dec 8 files: [int32 nameLen][name]
## [int32 frameCount][float firstTime][int32 jointCount], then frames.
parse_legacy_header <- function(path) {
  con <- file(path, "rb"); on.exit(close(con))
  name_len <- suppressWarnings(readBin(con, "integer", size = 4, endian = "little"))
  if (!is.finite(name_len) || name_len < 1 || name_len > 256) return(NULL)
  name_raw <- readBin(con, "raw", n = name_len)
  rest <- readBin(con, "raw", n = 12)
  if (length(rest) < 12) return(NULL)
  list(
    format = "legacy",
    identifier = enc2utf8(rawToChar(name_raw)),
    frames = i32_at(rest, 0),
    first_time = f32_at(rest, 4),
    joint_count = i32_at(rest, 8)
  )
}

## --- filename helpers --------------------------------------------------------
uuid_from_filename <- function(fn) {
  m <- regmatches(fn, regexpr(
    "[0-9A-Fa-f]{8}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{12}", fn))
  if (length(m) == 1 && nzchar(m)) m else NA_character_
}

short_filename <- function(fn) {
  s <- sub("^\\d{8}_\\d{6}_", "", fn)   # drop the leading datetime
  gsub("([0-9A-Fa-f]{8})-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{12}",
       "\\1", s)                        # shorten GUIDs to their first 8 digits
}

## --- frame Flags and joint LocationFlags bits (file-type.md) ----------------
FLAG_HEAD_TRACKED  <- 1
FLAG_LEFT_TRACKED  <- 2
FLAG_RIGHT_TRACKED <- 4
FLAG_BODY_PRESENT  <- 8
FLAG_BODY_ACTIVE   <- 16
JOINT_POS_TRACKED  <- 8

## --- Meta joint table: EOculusXRBoneID order, 1-based in R ------------------
wod_joint_names <- c(
  "BodyRoot", "BodyHips", "BodySpineLower", "BodySpineMiddle", "BodySpineUpper",
  "BodyChest", "BodyNeck", "BodyHead",
  "BodyLeftShoulder", "BodyLeftScapula", "BodyLeftArmUpper", "BodyLeftArmLower",
  "BodyLeftHandWristTwist",
  "BodyRightShoulder", "BodyRightScapula", "BodyRightArmUpper", "BodyRightArmLower",
  "BodyRightHandWristTwist",
  "BodyLeftHandPalm", "BodyLeftHandWrist",
  "BodyLeftHandThumbMetacarpal", "BodyLeftHandThumbProximal", "BodyLeftHandThumbDistal", "BodyLeftHandThumbTip",
  "BodyLeftHandIndexMetacarpal", "BodyLeftHandIndexProximal", "BodyLeftHandIndexIntermediate", "BodyLeftHandIndexDistal", "BodyLeftHandIndexTip",
  "BodyLeftHandMiddleMetacarpal", "BodyLeftHandMiddleProximal", "BodyLeftHandMiddleIntermediate", "BodyLeftHandMiddleDistal", "BodyLeftHandMiddleTip",
  "BodyLeftHandRingMetacarpal", "BodyLeftHandRingProximal", "BodyLeftHandRingIntermediate", "BodyLeftHandRingDistal", "BodyLeftHandRingTip",
  "BodyLeftHandLittleMetacarpal", "BodyLeftHandLittleProximal", "BodyLeftHandLittleIntermediate", "BodyLeftHandLittleDistal", "BodyLeftHandLittleTip",
  "BodyRightHandPalm", "BodyRightHandWrist",
  "BodyRightHandThumbMetacarpal", "BodyRightHandThumbProximal", "BodyRightHandThumbDistal", "BodyRightHandThumbTip",
  "BodyRightHandIndexMetacarpal", "BodyRightHandIndexProximal", "BodyRightHandIndexIntermediate", "BodyRightHandIndexDistal", "BodyRightHandIndexTip",
  "BodyRightHandMiddleMetacarpal", "BodyRightHandMiddleProximal", "BodyRightHandMiddleIntermediate", "BodyRightHandMiddleDistal", "BodyRightHandMiddleTip",
  "BodyRightHandRingMetacarpal", "BodyRightHandRingProximal", "BodyRightHandRingIntermediate", "BodyRightHandRingDistal", "BodyRightHandRingTip",
  "BodyRightHandLittleMetacarpal", "BodyRightHandLittleProximal", "BodyRightHandLittleIntermediate", "BodyRightHandLittleDistal", "BodyRightHandLittleTip",
  "BodyLeftUpperLeg", "BodyLeftLowerLeg", "BodyLeftFootAnkleTwist", "BodyLeftFootAnkle",
  "BodyLeftFootSubtalar", "BodyLeftFootTransverse", "BodyLeftFootBall",
  "BodyRightUpperLeg", "BodyRightLowerLeg", "BodyRightFootAnkleTwist", "BodyRightFootAnkle",
  "BodyRightFootSubtalar", "BodyRightFootTransverse", "BodyRightFootBall")

wod_joint_parent <- c(              # parent index (1-based), NA for the root
  NA, 1, 2, 3, 4, 5, 6, 7,          # 1-8    root .. head
  6, 9, 10, 11, 12,                 # 9-13   left shoulder chain
  6, 14, 15, 16, 17,                # 14-18  right shoulder chain
  20, 13,                           # 19-20  left palm, left wrist
  19, 21, 22, 23,                   # 21-24  left thumb
  19, 25, 26, 27, 28,               # 25-29  left index
  19, 30, 31, 32, 33,               # 30-34  left middle
  19, 35, 36, 37, 38,               # 35-39  left ring
  19, 40, 41, 42, 43,               # 40-44  left little
  46, 18,                           # 45-46  right palm, right wrist
  45, 47, 48, 49,                   # 47-50  right thumb
  45, 51, 52, 53, 54,               # 51-55  right index
  45, 56, 57, 58, 59,               # 56-60  right middle
  45, 61, 62, 63, 64,               # 61-65  right ring
  45, 66, 67, 68, 69,               # 66-70  right little
  2, 71, 72, 73, 74, 75, 76,        # 71-77  left leg, from the hips
  2, 78, 79, 80, 81, 82, 83)        # 78-84  right leg, from the hips

wod_joint_group <- rep("Torso", 84)
wod_joint_group[c(7, 8)] <- "Head"
wod_joint_group[c(9:13, 19:44, 71:77)] <- "Left"
wod_joint_group[c(14:18, 45:70, 78:84)] <- "Right"

## --- read every frame of one WODMREC1 part (Meta body layout) ---------------
## Frame layout (file-type.md): double SampleTime, uint64 Frame, uint8 Flags,
## 3 reserved bytes, then float[7] blocks for Head, LeftHand, RightHand and
## TrackingToWorld (qx, qy, qz, qw, x, y, z each), then the body state block
## (float Confidence, int32 SkeletonChangedCount, float Time, uint8 IsActive
## plus 3 unused bytes), then BodyRecordCount x 32-byte joint records (pos,
## quat, LocationFlags). Everything from the head block onwards is 4-byte
## aligned, so the floats are read in one bulk call and the LocationFlags in
## one bulk integer call.
read_wodmrec1_frames <- function(path) {
  h <- parse_wodmrec1_header(path)
  if (is.null(h)) return(NULL)
  if (h$body_source != 1) {
    cat("  Skipping", basename(path), "- only the Meta body layout is supported\n")
    return(NULL)
  }

  n  <- h$frames
  rc <- h$body_record_cnt
  fs <- h$frame_size
  bs <- h$body_state_sz
  rs <- h$body_record_sz
  if (fs != 132 + bs + rc * rs) return(NULL)      # unexpected frame layout

  con <- file(path, "rb"); on.exit(close(con))
  seek(con, where = h$header_size)
  raw <- readBin(con, "raw", n = n * fs)

  joint_off        <- 132 + bs                   # joint block offset within a frame
  floats_per_frame <- (fs - 20) %/% 4            # floats from the head block to the frame end
  jb_f             <- (joint_off - 20) %/% 4 + 1 # first joint float within those floats
  bs_f             <- (132 - 20) %/% 4 + 1       # first body-state float (Confidence)

  sample_time <- numeric(n); fr_flags <- integer(n); frame_num <- numeric(n)
  head_t <- matrix(0, n, 7); lh_t <- matrix(0, n, 7); rh_t <- matrix(0, n, 7)
  t2w    <- matrix(0, n, 7)
  jpos   <- array(0, c(n, rc, 3)); jquat <- array(0, c(n, rc, 4))
  jflags <- matrix(0, n, rc)
  body_conf <- numeric(n); body_time <- numeric(n)
  body_changed <- integer(n); body_state_active <- integer(n)

  pos_idx  <- outer((0:(rc - 1)) * 8, jb_f + 0:2, "+")   # rc x 3 float indices
  quat_idx <- outer((0:(rc - 1)) * 8, jb_f + 3:6, "+")   # rc x 4 float indices
  flag_idx <- seq.int(8, rc * rs %/% 4, by = 8)          # LocationFlags slot of each record

  for (f in seq_len(n)) {
    b <- (f - 1) * fs
    sample_time[f] <- f64_at(raw, b)
    frame_num[f]   <- u64_at(raw, b + 8)
    fr_flags[f]    <- as.integer(raw[b + 17])
    fl <- readBin(slice(raw, b + 20, fs - 20), "double", size = 4,
                  n = floats_per_frame, endian = "little")
    head_t[f, ] <- fl[1:7]
    lh_t[f, ]   <- fl[8:14]
    rh_t[f, ]   <- fl[15:21]
    t2w[f, ]    <- fl[22:28]
    body_conf[f]  <- fl[bs_f]                        # body state: Confidence
    body_time[f]  <- fl[bs_f + 2]                     # body state: Time
    body_changed[f] <- i32_at(raw, b + 136)           # body state: SkeletonChangedCount
    body_state_active[f] <- as.integer(raw[b + 145])   # body state: IsActive
    jpos[f, , 1]  <- fl[pos_idx[, 1]]; jpos[f, , 2]  <- fl[pos_idx[, 2]]; jpos[f, , 3]  <- fl[pos_idx[, 3]]
    jquat[f, , 1] <- fl[quat_idx[, 1]]; jquat[f, , 2] <- fl[quat_idx[, 2]]
    jquat[f, , 3] <- fl[quat_idx[, 3]]; jquat[f, , 4] <- fl[quat_idx[, 4]]
    ji <- suppressWarnings(readBin(slice(raw, b + joint_off, rc * rs), "integer",
                                   size = 4, n = (rc * rs) %/% 4, endian = "little"))
    jflags[f, ] <- ji[flag_idx]
  }

  list(sample_time = sample_time, frame_num = frame_num, fr_flags = fr_flags,
       head = head_t, left_hand = lh_t, right_hand = rh_t, t2w = t2w,
       jpos = jpos, jquat = jquat, jflags = jflags,
       body_conf = body_conf, body_time = body_time,
       body_changed = body_changed, body_state_active = body_state_active)
}

## --- combine all parts of one recording --------------------------------------
## rec_rows needs the columns file, recording_id and part_index; cache_dir is
## the directory the part files live in. Parts are de-duplicated by part
## index (a part can reach the server twice, see file-type.md) and joined in
## part order. Sample times and frame numbers continue across parts.
combine_recording_frames <- function(rec_rows, cache_dir) {
  rec_rows <- rec_rows[!duplicated(rec_rows$part_index), ]
  rec_rows <- rec_rows[order(rec_rows$part_index), , drop = FALSE]

  part_data <- list(); part_idx <- integer(0)
  for (i in seq_len(nrow(rec_rows))) {
    p <- tryCatch(read_wodmrec1_frames(file.path(cache_dir, rec_rows$file[i])),
                  error = function(e) NULL)
    if (!is.null(p)) {
      part_data[[length(part_data) + 1L]] <- p
      part_idx <- c(part_idx, as.integer(rec_rows$part_index[i]))
    }
  }
  if (!length(part_data)) return(NULL)

  n  <- sum(vapply(part_data, function(p) length(p$sample_time), numeric(1)))
  rc <- dim(part_data[[1]]$jpos)[2]
  out <- list(
    sample_time = numeric(n), frame_num = numeric(n), fr_flags = integer(n),
    part_index = integer(n),
    head = matrix(0, n, 7), left_hand = matrix(0, n, 7),
    right_hand = matrix(0, n, 7), t2w = matrix(0, n, 7),
    jpos = array(0, c(n, rc, 3)), jquat = array(0, c(n, rc, 4)),
    jflags = matrix(0, n, rc),
    body_conf = numeric(n), body_time = numeric(n),
    body_changed = integer(n), body_state_active = integer(n))
  at <- 1L
  for (i in seq_along(part_data)) {
    p <- part_data[[i]]
    k   <- length(p$sample_time)
    idx <- at:(at + k - 1L)
    out$sample_time[idx]       <- p$sample_time
    out$frame_num[idx]         <- p$frame_num
    out$fr_flags[idx]          <- p$fr_flags
    out$part_index[idx]        <- rep(part_idx[i], k)
    out$head[idx, ]            <- p$head
    out$left_hand[idx, ]       <- p$left_hand
    out$right_hand[idx, ]      <- p$right_hand
    out$t2w[idx, ]             <- p$t2w
    out$jpos[idx, , ]          <- p$jpos
    out$jquat[idx, , ]         <- p$jquat
    out$jflags[idx, ]          <- p$jflags
    out$body_conf[idx]         <- p$body_conf
    out$body_time[idx]         <- p$body_time
    out$body_changed[idx]      <- p$body_changed
    out$body_state_active[idx] <- p$body_state_active
    at <- at + k
  }
  out
}

## --- quaternion (x, y, z, w) to 3x3 rotation matrix --------------------------
quat_to_rotmat <- function(q) {
  x <- q[1]; y <- q[2]; z <- q[3]; w <- q[4]
  matrix(c(1 - 2*(y*y + z*z), 2*(x*y - z*w), 2*(x*z + y*w),
           2*(x*y + z*w), 1 - 2*(x*x + z*z), 2*(y*z - x*w),
           2*(x*z - y*w), 2*(y*z + x*w), 1 - 2*(x*x + y*y)),
         nrow = 3, byrow = TRUE)
}
