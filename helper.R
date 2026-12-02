# helper.R

# ==============================================================================
# 1. Audio Preprocessing (Preserved from original app)
# ==============================================================================
preprocess_wav <- function(path,
                           pre_emph_coeff = NULL,
                           noise_reduction = "None",
                           filter_type = "None",
                           cutoff_highpass = NULL,
                           cutoff_lowpass = NULL,
                           filter_order = 4,
                           normalise = TRUE) {
  noise_reduction <- match.arg(tolower(noise_reduction), c("none", "s", "ns"))
  filter_type <- match.arg(tolower(filter_type), c("none", "lowpass", "highpass", "bandpass"))
  
  wav_obj <- readWave(path)
  
  sample_rate <- wav_obj@samp.rate
  nyquist <- sample_rate / 2
  is_stereo <- wav_obj@stereo
  
  # Type Conversion: Map integers (-32768:32767) to decimals (-1:1)
  wav_obj@left <- as.numeric(wav_obj@left) / 32768
  if (wav_obj@stereo) wav_obj@right <- as.numeric(wav_obj@right) / 32768
  wav_obj@bit <- 32
  wav_obj@pcm <- FALSE
  
  # Remove DC component
  wav_obj@left <- wav_obj@left - mean(wav_obj@left, na.rm = TRUE)
  if (wav_obj@stereo) wav_obj@right <- wav_obj@right - mean(wav_obj@right, na.rm = TRUE)
  
  # Apply Pre-emphasis
  if (!is.null(pre_emph_coeff)) {
    b <- c(1, -pre_emph_coeff)
    a <- 1
    wav_obj@left <- as.numeric(signal::filter(b, a, as.numeric(wav_obj@left)))
    if (is_stereo) {
      wav_obj@right <- as.numeric(signal::filter(b, a, as.numeric(wav_obj@right)))
    }
  }
  
  # Apply Band filters
  if (filter_type != "none") {
    filter_coeffs <- NULL
    
    if (filter_type == "lowpass") {
      if (is.null(cutoff_lowpass)) stop("cutoff_lowpass must be provided for lowpass filter.")
      if (cutoff_lowpass <= 0 || cutoff_lowpass >= nyquist) {
        stop("cutoff_lowpass must be between 0 and Nyquist frequency (", nyquist, " Hz).")
      }
      Wn <- cutoff_lowpass / nyquist
      filter_coeffs <- butter(n = filter_order, W = Wn, type = "low")
    } else if (filter_type == "highpass") {
      if (is.null(cutoff_highpass)) stop("cutoff_highpass must be provided for highpass filter.")
      if (cutoff_highpass <= 0 || cutoff_highpass >= nyquist) {
        stop("cutoff_highpass must be between 0 and Nyquist frequency (", nyquist, " Hz).")
      }
      Wn <- cutoff_highpass / nyquist
      filter_coeffs <- butter(n = filter_order, W = Wn, type = "high")
    } else if (filter_type == "bandpass") {
      if (is.null(cutoff_highpass) || is.null(cutoff_lowpass)) {
        stop("cutoff_highpass and cutoff_lowpass must be provided for bandpass filter.")
      }
      if (cutoff_highpass <= 0 || cutoff_lowpass <= 0 || cutoff_highpass >= cutoff_lowpass || cutoff_lowpass >= nyquist) {
        stop("Bandpass cutoffs must satisfy 0 < cutoff_highpass < cutoff_lowpass < Nyquist frequency (", nyquist, " Hz).")
      }
      Wn <- c(cutoff_highpass / nyquist, cutoff_lowpass / nyquist)
      filter_coeffs <- butter(n = filter_order, W = Wn, type = "pass")
    }
    
    if (!is.null(filter_coeffs)) {
      wav_obj@left <- filtfilt(filter_coeffs, as.numeric(wav_obj@left))
      if (is_stereo) {
        wav_obj@right <- filtfilt(filter_coeffs, as.numeric(wav_obj@right))
      }
    }
  }
  
  if (isTRUE(normalise)) {
    wav_obj@left <- wav_obj@left - mean(wav_obj@left, na.rm = TRUE)
    if (wav_obj@stereo) {
      wav_obj@right <- wav_obj@right - mean(wav_obj@right, na.rm = TRUE)
    }
    
    max_val <- max(abs(c(wav_obj@left, if (wav_obj@stereo) wav_obj@right else NULL)))
    if (max_val > 0) {
      wav_obj@left <- (wav_obj@left / max_val) * 0.9
      if (wav_obj@stereo) {
        wav_obj@right <- (wav_obj@right / max_val) * 0.9
      }
    }
  }
  
  return(wav_obj)
}

# ==============================================================================
# 2. Automatic Audio Root Detection, Path Resolution & Timestamp Parsing
# ==============================================================================

#' Auto-detect the audio root directory when master_features.csv is uploaded via fileInput().
detect_audio_root <- function(master_dt, default_root = here::here("Output")) {
  if (!"filepath" %in% names(master_dt) || nrow(master_dt) == 0) {
    return(normalizePath(default_root, winslash = "/", mustWork = FALSE))
  }
  
  sample_paths <- unique(na.omit(trimws(as.character(master_dt$filepath))))
  sample_paths <- sample_paths[nzchar(sample_paths)]
  if (length(sample_paths) == 0) {
    return(normalizePath(default_root, winslash = "/", mustWork = FALSE))
  }
  
  first_clean <- gsub("\\\\", "/", sample_paths[1])
  fname       <- basename(first_clean)
  parent_dir  <- basename(dirname(first_clean))
  recorded_root <- dirname(dirname(first_clean)) # e.g., ".../Output" from ".../Output/Squawk/clip.wav"
  
  candidate_roots <- unique(c(
    default_root,
    recorded_root,
    here::here(),
    dirname(here::here())
  ))
  
  for (root in candidate_roots) {
    if (!is.na(root) && nzchar(root) && dir.exists(root)) {
      p_sub  <- if (!parent_dir %in% c(".", "/")) file.path(root, parent_dir, fname) else ""
      p_flat <- file.path(root, fname)
      if ((nzchar(p_sub) && file.exists(p_sub)) || file.exists(p_flat)) {
        return(normalizePath(root, winslash = "/", mustWork = FALSE))
      }
    }
  }
  
  normalizePath(default_root, winslash = "/", mustWork = FALSE)
}

#' Build a one-time filename -> full path lookup table under audio_root.
index_master_wavs <- function(audio_root) {
  if (is.null(audio_root) || !dir.exists(audio_root)) {
    return(character(0))
  }
  wavs <- list.files(
    path        = audio_root,
    pattern     = "\\.wav$",
    ignore.case = TRUE,
    recursive   = TRUE,
    full.names  = TRUE
  )
  if (length(wavs) == 0) return(character(0))
  stats::setNames(normalizePath(wavs, winslash = "/", mustWork = FALSE), basename(wavs))
}

#' Resolve a clip's filepath relative to the audio root directory.
resolve_clip_from_root <- function(raw_path, audio_root, wav_index = NULL) {
  clean_raw  <- gsub("\\\\", "/", trimws(as.character(raw_path)))
  audio_root <- normalizePath(trimws(as.character(audio_root)), winslash = "/", mustWork = FALSE)
  
  fname      <- basename(clean_raw)
  parent_dir <- basename(dirname(clean_raw))
  
  candidates <- c(
    # 1. Relative path directly beneath audio_root (e.g. "Squawk/clip.wav")
    file.path(audio_root, sub("^\\./", "", clean_raw)),
    # 2. Class subfolder + filename beneath audio_root (e.g. "<audio_root>/Squawk/clip_run1.wav")
    if (!parent_dir %in% c(".", "/")) file.path(audio_root, parent_dir, fname) else NULL,
    # 3. Flat file directly inside audio_root
    file.path(audio_root, fname),
    # 4. Pre-indexed recursive match anywhere inside audio_root
    if (!is.null(wav_index) && fname %in% names(wav_index)) unname(wav_index[[fname]]) else NULL,
    # 5. Original recorded path as-is
    clean_raw
  )
  
  for (cand in unique(candidates)) {
    if (!is.na(cand) && nzchar(cand) && file.exists(cand)) {
      return(normalizePath(cand, winslash = "/", mustWork = FALSE))
    }
  }
  
  if (!parent_dir %in% c(".", "/")) {
    return(file.path(audio_root, parent_dir, fname))
  }
  file.path(audio_root, fname)
}

#' Extract clip_start and clip_end (in seconds) encoded in a pre-clipped filename.
parse_clip_times <- function(filepath, custom_regex = NULL) {
  stem <- tools::file_path_sans_ext(basename(filepath))
  
  patterns <- c(
    if (!is.null(custom_regex) && nzchar(trimws(custom_regex))) trimws(custom_regex) else NULL,
    "_([0-9]+(?:\\.[0-9]+)?)-([0-9]+(?:\\.[0-9]+)?)(?:_run[0-9]+)?$"
  )
  
  for (pat in patterns) {
    m <- stringr::str_match(stem, pat)
    if (!is.na(m[1, 1]) && !is.na(m[1, 2]) && !is.na(m[1, 3])) {
      c_start <- suppressWarnings(as.numeric(m[1, 2]))
      c_end   <- suppressWarnings(as.numeric(m[1, 3]))
      if (is.finite(c_start) && is.finite(c_end) && c_end > c_start) {
        return(list(
          clip_start = c_start,
          clip_end   = c_end,
          parse_ok   = TRUE
        ))
      }
    }
  }
  
  list(clip_start = NA_real_, clip_end = NA_real_, parse_ok = FALSE)
}

# ==============================================================================
# 3. Subsampling & Blind Queue Builder
# ==============================================================================

#' Build a randomly subsampled, path-fixed, offset-corrected table from master_features.csv.
prepare_blind_sample <- function(master_dt,
                                 audio_root,
                                 sample_mode = "percent",
                                 sample_value = 10,
                                 seed = 42,
                                 group_by_event = TRUE,
                                 custom_regex = NULL) {
  dt <- as.data.table(copy(master_dt))
  
  required_cols <- c("filepath", "start_time", "end_time", "user_class")
  missing_cols <- setdiff(required_cols, names(dt))
  if (length(missing_cols) > 0) {
    stop("Missing required columns in master_features.csv: ", paste(missing_cols, collapse = ", "))
  }
  
  dt <- dt[!is.na(filepath) & nzchar(trimws(filepath)) & !is.na(user_class) & nzchar(trimws(user_class))]
  if (nrow(dt) == 0) {
    stop("No rows with valid 'filepath' and 'user_class' found in master_features.csv.")
  }
  
  if (!"run_id" %in% names(dt)) dt[, run_id := .I]
  if (!"file_id" %in% names(dt)) dt[, file_id := tools::file_path_sans_ext(basename(filepath))]
  if (!"source_file" %in% names(dt)) dt[, source_file := NA_character_]
  
  # Group by (filepath, run_id) so multi-window calls merge from first window start
  # to last window end without merging distinct run_id events in the same WAV file
  if (isTRUE(group_by_event)) {
    candidates <- dt[, .(
      orig_start_time = min(as.numeric(start_time), na.rm = TRUE),
      orig_end_time   = max(as.numeric(end_time), na.rm = TRUE),
      old_annotation  = as.character(user_class[1]),
      file_id         = as.character(file_id[1]),
      source_file     = as.character(source_file[1]),
      n_windows       = .N
    ), by = .(filepath, run_id)]
  } else {
    candidates <- dt[, .(
      filepath        = as.character(filepath),
      run_id          = run_id,
      orig_start_time = as.numeric(start_time),
      orig_end_time   = as.numeric(end_time),
      old_annotation  = as.character(user_class),
      file_id         = as.character(file_id),
      source_file     = as.character(source_file),
      n_windows       = 1L
    )]
  }
  
  total_n <- nrow(candidates)
  k <- if (identical(sample_mode, "percent")) {
    max(1L, min(total_n, as.integer(round(total_n * (as.numeric(sample_value) / 100)))))
  } else {
    max(1L, min(total_n, as.integer(sample_value)))
  }
  
  set.seed(as.integer(seed))
  sampled <- candidates[sample(.N, size = k, replace = FALSE)]
  sampled[, queue_idx := .I]
  
  wav_index <- index_master_wavs(audio_root)
  
  parsed_list <- lapply(seq_len(nrow(sampled)), function(i) {
    resolved <- resolve_clip_from_root(
      raw_path   = sampled$filepath[i],
      audio_root = audio_root,
      wav_index  = wav_index
    )
    bounds <- parse_clip_times(resolved, custom_regex = custom_regex)
    
    clip_dur  <- if (bounds$parse_ok) (bounds$clip_end - bounds$clip_start) else NA_real_
    raw_start <- if (bounds$parse_ok) (sampled$orig_start_time[i] - bounds$clip_start) else NA_real_
    raw_end   <- if (bounds$parse_ok) (sampled$orig_end_time[i] - bounds$clip_start) else NA_real_
    
    in_bounds <- isTRUE(bounds$parse_ok) && (raw_end > 0) && (raw_start < clip_dur)
    rel_start <- if (in_bounds) max(0, min(clip_dur, raw_start)) else NA_real_
    rel_end   <- if (in_bounds) max(0, min(clip_dur, raw_end)) else NA_real_
    
    data.table(
      resolved_path  = resolved,
      file_exists    = file.exists(resolved),
      clip_filename  = basename(resolved),
      clip_start_sec = bounds$clip_start,
      clip_end_sec   = bounds$clip_end,
      parse_ok       = bounds$parse_ok,
      rel_start_time = rel_start,
      rel_end_time   = rel_end,
      has_highlight  = in_bounds && (rel_end > rel_start)
    )
  })
  
  cbind(sampled, rbindlist(parsed_list))
}

# ==============================================================================
# 4. Plotly Highlight + Playhead Shape Builder
# ==============================================================================

build_plot_shapes <- function(chunk, playhead = 0) {
  shapes <- list()
  
  if (isTRUE(chunk$has_highlight)) {
    shapes[[length(shapes) + 1]] <- list(
      type      = "rect",
      x0        = chunk$rel_start,
      x1        = chunk$rel_end,
      y0        = 0,
      y1        = 1,
      yref      = "paper",
      fillcolor = "rgba(255, 193, 7, 0.25)",
      line      = list(color = "#ff9800", width = 1.5, dash = "dash"),
      layer     = "above"
    )
  }
  
  ph <- max(0, min(chunk$duration, as.numeric(playhead)))
  shapes[[length(shapes) + 1]] <- list(
    type  = "line",
    x0    = ph,
    x1    = ph,
    y0    = 0,
    y1    = 1,
    yref  = "paper",
    line  = list(color = "red", width = 2),
    layer = "above"
  )
  
  shapes
}

# ==============================================================================
# 5. Atomic Validation CSV Writer
# ==============================================================================

record_blind_annotation <- function(row_dt, new_label, annotator_id, out_csv_path, file_ok = TRUE) {
  dir.create(dirname(out_csv_path), recursive = TRUE, showWarnings = FALSE)
  
  out_row <- data.table(
    clip_filename   = row_dt$clip_filename,
    orig_filepath   = row_dt$filepath,
    resolved_path   = row_dt$resolved_path,
    file_id         = row_dt$file_id,
    source_file     = row_dt$source_file,
    run_id          = row_dt$run_id,
    clip_start_sec  = row_dt$clip_start_sec,
    clip_end_sec    = row_dt$clip_end_sec,
    orig_start_time = row_dt$orig_start_time,
    orig_end_time   = row_dt$orig_end_time,
    rel_start_time  = row_dt$rel_start_time,
    rel_end_time    = row_dt$rel_end_time,
    old_annotation  = row_dt$old_annotation,
    new_annotation  = as.character(new_label),
    agreement       = identical(as.character(row_dt$old_annotation), as.character(new_label)),
    audio_loaded    = isTRUE(file_ok),
    annotator_id    = trimws(as.character(annotator_id)),
    reviewed_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
  
  data.table::fwrite(out_row, file = out_csv_path, append = file.exists(out_csv_path))
  return(out_row)
}