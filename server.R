# server.R
options(shiny.maxRequestSize = 200 * 1024^2)

server <- function(input, output, session) {
  
  observe({
    withProgress(message = "System Startup", value = 0, {
      incProgress(0.5, detail = "Loading Bioacoustic Toolkits...")
      incProgress(0.5, detail = "Opening Blind Validation Workspace...")
      shinyjs::hide("loading_page")
      shinyjs::show("app_workspace")
    })
  }, priority = 10)
  
  # Server-side reactive storage (old_annotation is NEVER sent to UI outputs)
  data_storage <- reactiveValues(
    master_dt     = NULL,
    sample_table  = NULL,
    current_idx   = 1L,
    completed_dt  = data.table(),
    output_csv    = NULL
  )
  
  playhead_time <- reactiveVal(0)
  is_submitting <- reactiveVal(FALSE)
  classification_btns <- c("btn_squawk", "btn_alarm", "btn_other", "btn_noise", "btn_unknown")
  
  # Helper to load master_features.csv and lock root_dir to its parent directory
  load_master_csv <- function(csv_path) {
    csv_path <- normalizePath(gsub("\\\\", "/", trimws(csv_path)), winslash = "/", mustWork = FALSE)
    if (!nzchar(csv_path) || !file.exists(csv_path)) {
      showNotification(paste("File not found:", csv_path), type = "error")
      return(FALSE)
    }
    
    dt <- tryCatch(
      data.table::fread(csv_path),
      error = function(e) {
        showNotification(paste("Error reading CSV:", e$message), type = "error")
        NULL
      }
    )
    if (is.null(dt)) return(FALSE)
    
    root_dir <- dirname(csv_path)
    data_storage$master_dt <- dt
    updateTextInput(session, "audio_root_dir", value = root_dir)
    
    showNotification(
      sprintf("Loaded %s (%d rows). Root set to: %s", basename(csv_path), nrow(dt), root_dir),
      type = "message", duration = 5
    )
    TRUE
  }
  
  # 1. Cross-Platform Native File Picker (Windows & macOS)
  observeEvent(input$choose_master_btn, {
    csv_path <- tryCatch({
      if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
        rstudioapi::selectFile(
          caption = "Select master_features.csv",
          filter  = "CSV Files (*.csv)"
        )
      } else if (interactive()) {
        file.choose()
      } else {
        NULL
      }
    }, error = function(e) NULL)
    
    if (is.null(csv_path) || !nzchar(csv_path)) {
      showNotification(
        "File dialog cancelled or unavailable in terminal mode—paste the path directly into Root Folder.",
        type = "warning", duration = 5
      )
      return()
    }
    
    load_master_csv(csv_path)
  })
  
  # Dynamic subsample control (Percentage vs Fixed Count)
  output$sample_size_ui <- renderUI({
    max_n <- if (!is.null(data_storage$master_dt)) nrow(data_storage$master_dt) else 100L
    if (identical(input$sample_mode, "percent")) {
      sliderInput("sample_value", "Sample Percentage (%)", min = 1, max = 100, value = 10, step = 1)
    } else {
      numericInput("sample_value", sprintf("Number of Candidates (max %d)", max_n),
                   value = min(25L, max_n), min = 1L, max = max_n, step = 1L)
    }
  })
  
  # 2. Draw Blind Sample & Start Session
  observeEvent(input$start_sample_btn, {
    req(input$sample_value)
    
    raw_dir <- gsub("\\\\", "/", trimws(input$audio_root_dir))
    
    # Allow pasting either the full CSV path or the root folder directly into audio_root_dir
    if (nzchar(raw_dir) && grepl("\\.csv$", raw_dir, ignore.case = TRUE) && file.exists(raw_dir)) {
      if (!load_master_csv(raw_dir)) return()
      raw_dir <- dirname(normalizePath(raw_dir, winslash = "/", mustWork = FALSE))
    } else if (is.null(data_storage$master_dt) && nzchar(raw_dir) && dir.exists(raw_dir)) {
      candidate_csv <- file.path(raw_dir, "master_features.csv")
      if (file.exists(candidate_csv)) {
        if (!load_master_csv(candidate_csv)) return()
      }
    }
    
    if (is.null(data_storage$master_dt)) {
      showNotification("Please select master_features.csv first.", type = "error", duration = 5)
      return()
    }
    
    shinyjs::show("loading_overlay")
    on.exit(shinyjs::hide("loading_overlay"))
    
    root_dir <- if (nzchar(raw_dir)) {
      normalizePath(raw_dir, winslash = "/", mustWork = FALSE)
    } else {
      output_dir
    }
    
    sampled <- tryCatch({
      prepare_blind_sample(
        master_dt      = data_storage$master_dt,
        audio_root     = root_dir,
        sample_mode    = input$sample_mode,
        sample_value   = input$sample_value,
        seed           = input$random_seed,
        group_by_event = isTRUE(input$group_by_event),
        custom_regex   = input$custom_regex
      )
    }, error = function(e) {
      showNotification(e$message, type = "error", duration = 8)
      NULL
    })
    
    req(sampled)
    
    safe_id <- gsub("[^[:alnum:]]", "_", trimws(input$annotator_id))
    if (!nzchar(safe_id)) safe_id <- "blind_reviewer"
    ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
    out_csv <- file.path(root_dir, sprintf("blind_validation_%s_%s.csv", safe_id, ts))
    
    data_storage$sample_table <- sampled
    data_storage$current_idx  <- 1L
    data_storage$completed_dt <- data.table()
    data_storage$output_csv   <- out_csv
    
    # Save session state for mid-session resume
    saveRDS(
      list(
        sample_table = sampled,
        output_csv   = out_csv,
        annotator_id = trimws(input$annotator_id)
      ),
      session_state_path
    )
    
    missing_n  <- sum(!sampled$file_exists)
    unparsed_n <- sum(!sampled$parse_ok)
    if (missing_n > 0) {
      showNotification(
        sprintf("Warning: %d of %d sampled clips were not found under %s.", missing_n, nrow(sampled), root_dir),
        type = "warning", duration = 8
      )
    }
    if (unparsed_n > 0) {
      showNotification(
        sprintf("Note: Could not parse clip timestamps from %d filename(s); highlight overlay omitted for those clips.", unparsed_n),
        type = "warning", duration = 8
      )
    }
    
    shinyjs::hide("pre_process_sidebar")
    shinyjs::show("post_process_sidebar")
    shinyjs::hide("main_placeholder")
    shinyjs::show("main_ui")
  })
  
  # 3. Mid-Session Resume Logic
  observeEvent(input$resume_btn, {
    req(file.exists(session_state_path))
    state <- readRDS(session_state_path)
    
    sampled <- as.data.table(state$sample_table)
    out_csv <- state$output_csv
    completed <- if (!is.null(out_csv) && file.exists(out_csv)) {
      data.table::fread(out_csv)
    } else {
      data.table()
    }
    
    # Determine next unreviewed queue index by matching (orig_filepath, run_id)
    next_idx <- 1L
    if (nrow(completed) > 0 && all(c("orig_filepath", "run_id") %in% names(completed))) {
      done_keys <- paste0(completed$orig_filepath, "::", completed$run_id)
      all_keys  <- paste0(sampled$filepath, "::", sampled$run_id)
      unreviewed <- which(!all_keys %in% done_keys)
      next_idx <- if (length(unreviewed) > 0) min(unreviewed) else (nrow(sampled) + 1L)
    }
    
    if (next_idx > nrow(sampled)) {
      unlink(session_state_path)
      removeModal()
      showNotification("Previous session was already completed.", type = "message")
      return()
    }
    
    if (!is.null(state$annotator_id)) {
      updateTextInput(session, "annotator_id", value = state$annotator_id)
    }
    
    data_storage$sample_table <- sampled
    data_storage$completed_dt <- completed
    data_storage$output_csv   <- out_csv
    data_storage$current_idx  <- next_idx
    
    shinyjs::hide("pre_process_sidebar")
    shinyjs::show("post_process_sidebar")
    shinyjs::hide("main_placeholder")
    shinyjs::show("main_ui")
    
    removeModal()
    showNotification(
      sprintf("Resumed blind session at clip %d of %d (%d already saved).",
              next_idx, nrow(sampled), nrow(completed)),
      type = "message", duration = 5
    )
  })
  
  # 4. Current Clip Signal + Safe Error Catching + Offset-Corrected Highlight
  current_chunk_full <- reactive({
    req(data_storage$sample_table, data_storage$current_idx)
    idx <- data_storage$current_idx
    req(idx >= 1L, idx <= nrow(data_storage$sample_table))
    
    row <- data_storage$sample_table[idx]
    if (!isTRUE(row$file_exists)) {
      return(list(
        missing       = TRUE,
        error_msg     = paste("Pre-clipped audio file not found:", row$resolved_path),
        clip_filename = row$clip_filename
      ))
    }
    
    chunk_wave <- tryCatch(
      preprocess_wav(row$resolved_path, normalise = TRUE),
      error = function(e) e
    )
    
    if (inherits(chunk_wave, "error")) {
      return(list(
        missing       = TRUE,
        error_msg     = paste("Corrupt or unreadable WAV file:", row$clip_filename, "-", chunk_wave$message),
        clip_filename = row$clip_filename
      ))
    }
    
    duration    <- seewave::duration(chunk_wave)
    sample_rate <- chunk_wave@samp.rate
    
    n_samples <- length(chunk_wave@left)
    step_size <- max(1L, floor(n_samples / 5000L))
    downsampled_vector <- chunk_wave@left[seq(1L, n_samples, by = step_size)]
    osc_data    <- seewave::oscillo(downsampled_vector, f = sample_rate / step_size, plot = FALSE)
    time_vector <- seq(0, duration, length.out = nrow(osc_data))
    
    spec_data <- seewave::spectro(chunk_wave@left, f = sample_rate, plot = FALSE, osc = FALSE)
    freq_idx <- which(spec_data$freq <= 15)
    spec_data$freq <- spec_data$freq[freq_idx]
    spec_data$amp  <- spec_data$amp[freq_idx, , drop = FALSE]
    
    step_t <- max(1L, floor(length(spec_data$time) / 1000L))
    time_idx <- seq(1L, length(spec_data$time), by = step_t)
    spec_data$time <- spec_data$time[time_idx]
    spec_data$amp  <- spec_data$amp[, time_idx, drop = FALSE]
    
    rm(chunk_wave)
    
    has_hl <- isTRUE(row$has_highlight) && (row$rel_start_time < duration)
    rel_s  <- if (has_hl) max(0, row$rel_start_time) else NA_real_
    rel_e  <- if (has_hl) min(duration, row$rel_end_time) else NA_real_
    
    list(
      missing       = FALSE,
      queue_idx     = idx,
      clip_filename = row$clip_filename,
      resolved_path = row$resolved_path,
      duration      = duration,
      osc_data      = osc_data,
      time_vector   = time_vector,
      spec_data     = spec_data,
      has_highlight = has_hl && (rel_e > rel_s),
      rel_start     = rel_s,
      rel_end       = rel_e
    )
  })
  
  # 5. Button Gating (Unlocks automatically on missing/corrupt files; hotkeys always active)
  observe({
    req(data_storage$sample_table, data_storage$current_idx)
    idx <- data_storage$current_idx
    req(idx >= 1L, idx <= nrow(data_storage$sample_table))
    
    playhead_time(0)
    chunk <- current_chunk_full()
    
    if (!isTRUE(input$require_full_play) || isTRUE(chunk$missing)) {
      for (btn in classification_btns) shinyjs::enable(btn)
    } else {
      for (btn in classification_btns) shinyjs::disable(btn)
    }
  })
  
  observeEvent(input$audio_finished, {
    for (btn in classification_btns) shinyjs::enable(btn)
    showNotification("Audio finished. Classification buttons enabled.", type = "message", duration = 2)
  })
  
  # 6. Waveform & Spectrogram Plots (Offset-Corrected Highlight + Playhead)
  output$waveform_plot <- renderPlotly({
    chunk <- current_chunk_full()
    req(chunk, !isTRUE(chunk$missing))
    
    y_range <- range(chunk$osc_data[, 1], na.rm = TRUE)
    if (any(!is.finite(y_range))) y_range <- c(-1, 1)
    
    plot_ly(x = chunk$time_vector, y = chunk$osc_data[, 1], type = "scatter",
            mode = "lines", hoverinfo = "x+y", name = "Waveform") |>
      layout(
        xaxis  = list(range = c(0, chunk$duration), fixedrange = TRUE, title = "Clip Time (s)"),
        yaxis  = list(range = y_range, fixedrange = TRUE, title = "Amplitude"),
        shapes = build_plot_shapes(chunk, playhead = 0)
      )
  })
  
  output$spectrogram_plot <- renderPlotly({
    chunk <- current_chunk_full()
    req(chunk, !isTRUE(chunk$missing))
    
    amp_db <- chunk$spec_data$amp
    finite_vals <- amp_db[is.finite(amp_db)]
    min_db <- if (length(finite_vals) > 0) min(finite_vals, na.rm = TRUE) else -100
    amp_db[!is.finite(amp_db)] <- min_db
    
    plot_ly(z = amp_db, x = chunk$spec_data$time, y = chunk$spec_data$freq,
            type = "heatmap", colors = "inferno", hoverinfo = "x+y+z", showscale = FALSE) |>
      layout(
        xaxis  = list(range = c(0, chunk$duration), fixedrange = TRUE, title = "Clip Time (s)"),
        yaxis  = list(range = c(0, 13), title = "Frequency (kHz)"),
        shapes = build_plot_shapes(chunk, playhead = 0)
      )
  })
  
  observeEvent(playhead_time(), {
    chunk <- current_chunk_full()
    req(chunk, !isTRUE(chunk$missing))
    
    shapes <- build_plot_shapes(chunk, playhead = playhead_time())
    plotlyProxy("waveform_plot", session) |> plotlyProxyInvoke("relayout", list(shapes = shapes))
    plotlyProxy("spectrogram_plot", session) |> plotlyProxyInvoke("relayout", list(shapes = shapes))
  })
  
  # 7. HTML5 Audio Player
  output$audio_player <- renderUI({
    chunk <- current_chunk_full()
    req(chunk)
    
    if (isTRUE(chunk$missing)) {
      return(div(
        class = "alert alert-danger",
        tags$strong("Audio Unavailable: "), chunk$error_msg,
        tags$br(),
        tags$small("Buttons have been unlocked so you can log this item (e.g., 5: Unknown / Unsure) and continue.")
      ))
    }
    
    shiny::addResourcePath("active_clip_dir", dirname(chunk$resolved_path))
    audio_src <- paste0("active_clip_dir/", utils::URLencode(chunk$clip_filename, reserved = TRUE),
                        "?q=", chunk$queue_idx)
    
    audio_tag <- tags$audio(
      id       = "audio_element",
      src      = audio_src,
      type     = "audio/wav",
      autoplay = TRUE,
      controls = TRUE
    )
    
    js_script <- tags$script(HTML("
      var audio_player = document.getElementById('audio_element');
      if (window.updateTimer) clearInterval(window.updateTimer);
      if (audio_player) {
        const updatePlayhead = () => {
          Shiny.setInputValue('current_time', audio_player.currentTime, {priority: 'event'});
        };
        const startTimer = () => {
          if (!window.updateTimer) window.updateTimer = setInterval(updatePlayhead, 50);
        };
        const stopTimer = () => {
          if (window.updateTimer) { clearInterval(window.updateTimer); window.updateTimer = null; }
        };
        audio_player.addEventListener('play', startTimer);
        audio_player.addEventListener('playing', startTimer);
        audio_player.addEventListener('pause', stopTimer);
        audio_player.addEventListener('ended', () => {
          stopTimer();
          Shiny.setInputValue('audio_finished', Math.random(), {priority: 'event'});
        });
      }
    "))
    
    tagList(audio_tag, js_script)
  })
  
  observeEvent(input$current_time, {
    playhead_time(input$current_time)
  })
  
  # 8. Single-Pass Forward-Only Annotation Commit (Hotkeys 1-5 bypass playback gate)
  submit_blind_label <- function(new_label) {
    if (isTRUE(is_submitting())) return()
    req(data_storage$sample_table, data_storage$current_idx)
    idx <- data_storage$current_idx
    if (idx > nrow(data_storage$sample_table)) return()
    
    is_submitting(TRUE)
    on.exit(is_submitting(FALSE), add = TRUE)
    
    row_dt  <- data_storage$sample_table[idx]
    chunk   <- current_chunk_full()
    file_ok <- !isTRUE(chunk$missing)
    
    logged <- tryCatch(
      record_blind_annotation(
        row_dt       = row_dt,
        new_label    = new_label,
        annotator_id = input$annotator_id,
        out_csv_path = data_storage$output_csv,
        file_ok      = file_ok
      ),
      error = function(e) {
        showNotification(paste("Failed to write CSV:", e$message), type = "error")
        NULL
      }
    )
    req(logged)
    
    data_storage$completed_dt <- rbind(data_storage$completed_dt, logged)
    data_storage$current_idx  <- idx + 1L
    
    if (data_storage$current_idx > nrow(data_storage$sample_table)) {
      if (file.exists(session_state_path)) unlink(session_state_path)
      shinyjs::hide("app_workspace")
      shinyjs::show("completion_ui")
      showNotification("Blind validation complete! Output CSV saved.", type = "message")
    }
  }
  
  observeEvent(list(input$btn_squawk, input$hotkey_1), { submit_blind_label("Squawk") }, ignoreInit = TRUE)
  observeEvent(list(input$btn_alarm, input$hotkey_2),  { submit_blind_label("Alarm") }, ignoreInit = TRUE)
  observeEvent(list(input$btn_other, input$hotkey_3),  { submit_blind_label("Other Vocalisation") }, ignoreInit = TRUE)
  observeEvent(list(input$btn_noise, input$hotkey_4),  { submit_blind_label("Noise") }, ignoreInit = TRUE)
  observeEvent(list(input$btn_unknown, input$hotkey_5),{ submit_blind_label("Unknown") }, ignoreInit = TRUE)
  
  # Progress Bar & Clip Banner
  observeEvent(data_storage$current_idx, {
    req(data_storage$sample_table)
    total <- nrow(data_storage$sample_table)
    if (total > 0) {
      pct <- min(100, ((data_storage$current_idx - 1L) / total) * 100)
      shinyjs::runjs(sprintf("document.getElementById('progress_bar').style.width = '%s%%';", pct))
    }
  })
  
  output$file_info <- renderText({
    req(data_storage$sample_table, data_storage$current_idx)
    total <- nrow(data_storage$sample_table)
    idx   <- data_storage$current_idx
    req(idx <= total)
    row <- data_storage$sample_table[idx]
    
    offset_str <- if (isTRUE(row$has_highlight)) {
      sprintf(" | Highlight: %.2fs - %.2fs", row$rel_start_time, row$rel_end_time)
    } else {
      " | Highlight: unparsed/out-of-bounds"
    }
    
    sprintf("Clip %d of %d: %s%s", idx, total, row$clip_filename, offset_str)
  })
  
  output$output_path_display <- renderText({
    req(data_storage$output_csv)
    data_storage$output_csv
  })
  
  download_csv_handler <- downloadHandler(
    filename = function() {
      if (!is.null(data_storage$output_csv)) basename(data_storage$output_csv) else "blind_validation.csv"
    },
    content = function(file) {
      if (!is.null(data_storage$output_csv) && file.exists(data_storage$output_csv)) {
        file.copy(data_storage$output_csv, file)
      } else {
        data.table::fwrite(data_storage$completed_dt, file)
      }
    }
  )
  
  output$download_csv_sidebar  <- download_csv_handler
  output$download_csv_complete <- download_csv_handler
  
  observeEvent(input$restart_app, {
    if (file.exists(session_state_path)) unlink(session_state_path)
    shinyjs::hide("completion_ui")
    shinyjs::hide("main_ui")
    shinyjs::hide("post_process_sidebar")
    shinyjs::show("pre_process_sidebar")
    shinyjs::show("main_placeholder")
    shinyjs::show("app_workspace")
    
    data_storage$sample_table <- NULL
    data_storage$current_idx  <- 1L
    data_storage$completed_dt <- data.table()
  })
  
  # Detect interrupted blind validation session on startup
  isolate({
    if (file.exists(session_state_path)) {
      st <- tryCatch(readRDS(session_state_path), error = function(e) NULL)
      if (!is.null(st) && !is.null(st$sample_table) && nrow(st$sample_table) > 0) {
        done_n <- if (!is.null(st$output_csv) && file.exists(st$output_csv)) {
          nrow(data.table::fread(st$output_csv))
        } else {
          0L
        }
        rem_n <- nrow(st$sample_table) - done_n
        if (rem_n > 0) {
          showModal(modalDialog(
            title = "Interrupted Blind Validation Session Detected",
            sprintf("An unfinished session with %d of %d clips remaining was found. Would you like to resume?",
                    rem_n, nrow(st$sample_table)),
            footer = tagList(
              actionButton("resume_btn", "Yes, Resume", class = "btn-success"),
              modalButton("No, Start Fresh")
            )
          ))
        }
      }
    }
  })
  
  session$onSessionEnded(function() {
    stopApp()
  })
}