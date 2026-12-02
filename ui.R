# ui.R
ui <- fluidPage(
  useShinyjs(),
  
  # Startup Loading Screen
  div(
    id = "loading_page",
    style = "position: fixed; top: 0; left: 0; width: 100%; height: 100%;
             background: white; z-index: 10000; display: flex;
             flex-direction: column; justify-content: center; align-items: center;",
    h2("Blind Annotation Validation", style = "color: #007bff; font-weight: bold;"),
    div(
      class = "circular-loader-container",
      div(class = "loader-circle", tags$img(src = "loader.gif"))
    ),
    p("Initializing R packages...", style = "color: #666;")
  ),
  
  tags$head(
    tags$style(HTML("
      body { background-color: #f4f7f6; font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif; }
      .well { background-color: #fff; border-radius: 8px; box-shadow: 0 4px 6px rgba(0,0,0,0.1); border: 1px solid #ddd; }
      .btn-classify { margin-bottom: 10px; width: 100%; font-weight: bold; }
      .btn-classify:hover { filter: brightness(90%); transform: translateY(-1px); }
      #progress_container { background-color: #eee; border-radius: 13px; padding: 3px; margin-bottom: 15px; }
      #progress_bar { background-color: #007bff; width: 0%; height: 20px; border-radius: 10px; transition: width 0.4s ease; }
      #completion_ui { margin-top: 80px; }
      #audio_element { width: 100%; margin-top: 10px; }
      #file_info { font-weight: bold; color: #555; font-size: 1.05em; }
      .circular-loader-container {
        display: flex; justify-content: center; align-items: center;
        width: 100%; margin: 20px 0;
      }
      .loader-circle {
        width: 150px; height: 150px; overflow: hidden; border-radius: 50%;
        border: 3px solid #007bff; box-shadow: 0 4px 10px rgba(0,0,0,0.1);
        display: flex; justify-content: center; align-items: center;
      }
      .loader-circle img { height: 100%; width: 100%; object-fit: cover; }
    "))
  ),
  
  titlePanel("Squawk Spot — Blind Annotation Validation"),
  
  div(
    id = "loading_overlay",
    style = "display: none; position: fixed; top: 0; left: 0; width: 100%; height: 100%;
             background: rgba(255, 255, 255, 0.8); z-index: 9999; padding-top: 200px;",
    div(
      class = "circular-loader-container",
      div(class = "loader-circle", tags$img(src = "loader.gif"))
    ),
    h3("Subsampling & Parsing Clips...", style = "color: #333; text-align: center; margin-top: 20px;")
  ),
  
  shinyjs::hidden(
    div(
      id = "app_workspace",
      sidebarLayout(
        sidebarPanel(
          # SECTION 1: master_features.csv Selection & Subsampling
          div(
            id = "pre_process_sidebar",
            h4("Step 1: Load & Subsample"),
            actionButton(
              "choose_master_btn",
              "Select master_features.csv",
              class = "btn-default btn-block",
              icon  = icon("folder-open")
            ),
            br(),
            textInput(
              "audio_root_dir",
              "Root Folder (auto-set from master_features.csv)",
              value       = "",
              placeholder = "Auto-filled on select, or paste CSV/folder path"
            ),
            
            textInput("annotator_id", "Reviewer Initials / ID", placeholder = "e.g., JO", value = "JO"),
            radioButtons(
              "sample_mode",
              "Subsample By:",
              choices  = c("Percentage (%)" = "percent", "Candidate Count" = "count"),
              selected = "percent",
              inline   = TRUE
            ),
            uiOutput("sample_size_ui"),
            numericInput("random_seed", "Random Seed", value = 42, min = 1, step = 1),
            checkboxInput("group_by_event", "Group multi-window calls by (filepath, run_id)", value = TRUE),
            
            tags$details(
              tags$summary("Filename Timestamp Regex (Optional)"),
              br(),
              textInput("custom_regex", "Custom Clip Start/End Regex (2 groups)", value = "")
            ),
            br(),
            actionButton("start_sample_btn", "Draw Blind Sample", class = "btn-primary btn-block", icon = icon("random"))
          ),
          
          # SECTION 2: Blind Annotation Controls
          shinyjs::hidden(
            div(
              id = "post_process_sidebar",
              h4("Step 2: Blind Annotation"),
              span(class = "label label-info", "BLIND MODE: Prior user_class hidden"),
              br(), br(),
              
              div(id = "progress_container", div(id = "progress_bar")),
              textOutput("file_info"),
              hr(),
              
              actionButton("btn_squawk", "1: Squawk", class = "btn-success btn-classify"),
              actionButton("btn_alarm", "2: Alarm", class = "btn-info btn-classify"),
              actionButton("btn_other", "3: Other Vocalisation", class = "btn-warning btn-classify"),
              actionButton("btn_noise", "4: Noise / Background", class = "btn-danger btn-classify"),
              actionButton("btn_unknown", "5: Unknown / Unsure", class = "btn-secondary btn-classify"),
              
              p(tags$small("Hotkeys: Press 1–5 anytime to submit & advance immediately.")),
              checkboxInput("require_full_play", "Require full clip playback for button clicks", value = TRUE),
              hr(),
              downloadButton("download_csv_sidebar", "Download Current CSV", class = "btn-default btn-block")
            )
          )
        ),
        
        mainPanel(
          div(
            id = "main_placeholder",
            wellPanel(
              h3("Blind Validation Setup"),
              p("Select your master_features.csv on the left. The app automatically uses its folder as the root directory to locate your pre-clipped audio files."),
              p("Prior labels (user_class) are withheld during review, and highlight windows are offset-corrected using the start/end timestamps encoded in each pre-clipped filename.")
            )
          ),
          
          shinyjs::hidden(
            div(
              id = "main_ui",
              wellPanel(
                uiOutput("audio_player"),
                hr(),
                plotlyOutput("waveform_plot", height = "250px"),
                plotlyOutput("spectrogram_plot", height = "350px")
              ),
              
              tags$script(HTML("
                $(document).on('keydown', function(e) {
                  if (e.target.tagName !== 'INPUT' && e.target.tagName !== 'TEXTAREA') {
                    var inputId = '';
                    if (e.which == 49) inputId = 'hotkey_1';
                    if (e.which == 50) inputId = 'hotkey_2';
                    if (e.which == 51) inputId = 'hotkey_3';
                    if (e.which == 52) inputId = 'hotkey_4';
                    if (e.which == 53) inputId = 'hotkey_5';

                    if (inputId !== '') {
                      Shiny.setInputValue(inputId, Math.random(), {priority: 'event'});
                    }
                  }
                });
              "))
            )
          )
        )
      )
    )
  ),
  
  shinyjs::hidden(
    div(
      id = "completion_ui",
      fluidRow(
        column(
          width = 8, offset = 2,
          wellPanel(
            style = "text-align: center; padding: 50px;",
            h2("Blind Validation Complete!", style = "color: #28a745;"),
            p("All subsampled clips have been reviewed and saved to:"),
            tags$code(textOutput("output_path_display")),
            hr(),
            downloadButton("download_csv_complete", "Download Validation CSV", class = "btn-success btn-lg"),
            tags$span(style = "margin: 0 15px;", "OR"),
            actionButton("restart_app", "Draw New Subsample", class = "btn-primary btn-lg", icon = icon("sync"))
          )
        )
      )
    )
  )
)