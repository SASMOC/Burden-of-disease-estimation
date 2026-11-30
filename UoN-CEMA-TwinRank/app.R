library(shiny)
library(bslib)
library(bsicons)
library(readxl)
library(dplyr)
library(DT)
library(tibble)
library(writexl)
library(shinyjs)

# Custom colours
cema_orange <- "#fe7501"
cema_blue   <- "#27aae1"

ui <- page_sidebar(
  title = tagList(
    # -------- LOGO (place your logo in a www/ folder) --------
    tags$img(src = "CEMA_UoN Logo.svg", height = "40px", style = "margin-right: 10px; vertical-align: middle;"),
    tags$span(style = "color: #fe7501;", bs_icon("clipboard2-pulse")),
    tags$span(style = "color: #27aae1;", "UoN-CEMA TwinRank APP")
  ),
  theme = bs_theme(
    version     = 5,
    bootswatch  = "flatly",
    primary     = cema_orange,
    secondary   = cema_blue,
    bg          = "white",
    fg          = "#222222",
    base_font   = font_google("Inter"),
    heading_font = font_google("Inter")
  ) %>%
    bs_add_variables(
      "card-cap-bg" = "#f8f9fa",
      "card-border-color" = "#dee2e6",
      # -------- Make navbar background white --------
      "navbar-bg" = "white",
      "navbar-border-color" = "#dee2e6",
      "navbar-color" = "#222222",
      "navbar-hover-color" = "#fe7501"
    ),
  useShinyjs(),
  
  sidebar = sidebar(
    width = 380,
    card(
      card_header(tagList(bs_icon("upload"), "Step 1 – Upload"),
                  style = "background-color: #fe7501; color: white;"),
      fileInput("file", NULL, buttonLabel = "Browse…", accept = ".xlsx")
    ),
    card(
      card_header(tagList(bs_icon("funnel"), "Step 2 – Select Intervention(s)"),
                  style = "background-color: #27aae1; color: white;"),
      textInput("interv_search", "Search Intervention Number", placeholder = "Type to filter…"),
      uiOutput("interv_selector")
    ),
    card(
      card_header(tagList(bs_icon("filter"), "Step 3 – Select ICD code(s)"),
                  style = "background-color: #fe7501; color: white;"),
      uiOutput("icd_selector"),
      div(style = "margin-top:10px;",
          actionButton("compute", tagList(bs_icon("calculator"), "Compute Summary"),
                       class = "btn-primary btn-block", 
                       style = "background-color: #fe7501; border-color: #fe7501;"))
    ),
    card(
      class = "bg-light border-0",
      card_body(
        class = "small text-muted",
        "UoN-CEMA TwinRank: Rank interventions by their ICD‑11 mortality/morbidity spectrum. Select interventions, pick ICD codes, and compare against the full dataset."
      )
    )
  ),
  
  navset_card_tab(
    nav_panel(
      title = tagList(bs_icon("bar-chart"), "Summary"),
      uiOutput("value_boxes"),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span(tagList(bs_icon("table"), "Raw selected rows")),
          div(
            downloadButton("dl_rows_csv", "CSV", class = "btn-sm btn-outline-secondary"),
            downloadButton("dl_rows_xlsx", "Excel", class = "btn-sm btn-outline-secondary")
          ),
          style = "background-color: #27aae1; color: white;"
        ),
        DTOutput("selected_table")
      ),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span(tagList(bs_icon("list-stars"), "Intervention ranking by selected ICD spectrum")),
          div(
            downloadButton("dl_intervention_csv", "CSV", class = "btn-sm btn-outline-secondary"),
            downloadButton("dl_intervention_xlsx", "Excel", class = "btn-sm btn-outline-secondary")
          ),
          style = "background-color: #27aae1; color: white;"
        ),
        tableOutput("intervention_summary_table")
      ),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span(tagList(bs_icon("clipboard-data"), "Per‑code summary & ranks")),
          div(
            downloadButton("dl_summary_csv", "CSV", class = "btn-sm btn-outline-secondary"),
            downloadButton("dl_summary_xlsx", "Excel", class = "btn-sm btn-outline-secondary")
          ),
          style = "background-color: #27aae1; color: white;"
        ),
        tableOutput("summary_table")
      )
    ),
    nav_panel(
      title = tagList(bs_icon("database"), "Full dataset"),
      card(full_screen = TRUE, DTOutput("full_table"))
    )
  )
)

server <- function(input, output, session) {
  
  # ---------- Read data ----------
  raw_data <- reactive({
    req(input$file)
    df <- readxl::read_excel(input$file$datapath, sheet = 1)
    
    required_cols <- c("Final_Code", "Disease", "Intervention Number", "Intervention name",
                       "mortality/deaths", "morbidity/cases")
    missing <- setdiff(required_cols, names(df))
    validate(need(length(missing) == 0,
                  paste("Missing columns:", paste(missing, collapse = ", "))))
    
    df <- df %>%
      dplyr::mutate(`Intervention Number` = trimws(as.character(`Intervention Number`)))
    df
  })
  
  # ---------- Intervention selector ----------
  output$interv_selector <- renderUI({
    req(raw_data())
    choices <- sort(unique(raw_data()$`Intervention Number`))
    if (!is.null(input$interv_search) && nchar(input$interv_search) > 0) {
      pattern <- tolower(input$interv_search)
      choices <- choices[grepl(pattern, tolower(choices))]
    }
    tagList(
      div(style = "max-height:200px; overflow-y:auto;",
          checkboxGroupInput("sel_interv", NULL, choices = choices)),
      div(style = "margin-top:5px;",
          actionLink("select_all", paste("Select all (", length(choices), ")")),
          " | ", actionLink("clear_all", "Clear"))
    )
  })
  
  observeEvent(input$select_all, {
    choices <- sort(unique(raw_data()$`Intervention Number`))
    if (!is.null(input$interv_search) && nchar(input$interv_search) > 0)
      choices <- choices[grepl(tolower(input$interv_search), tolower(choices))]
    updateCheckboxGroupInput(session, "sel_interv", selected = choices)
  })
  
  observeEvent(input$clear_all, {
    updateCheckboxGroupInput(session, "sel_interv", selected = character(0))
  })
  
  # When intervention selection changes, update the ICD choices
  observeEvent(input$sel_interv, {
    if (is.null(input$sel_interv) || length(input$sel_interv) == 0) {
      updateCheckboxGroupInput(session, "sel_icd", selected = character(0))
      return()
    }
    allowed_icd <- raw_data() %>%
      dplyr::filter(`Intervention Number` %in% input$sel_interv) %>%
      dplyr::distinct(Final_Code) %>%
      dplyr::pull(Final_Code) %>%
      sort()
    updateCheckboxGroupInput(session, "sel_icd", selected = character(0))
    if (length(allowed_icd) > 0) {
      updateCheckboxGroupInput(session, "sel_icd", choices = allowed_icd)
    }
  }, ignoreNULL = FALSE)
  
  output$icd_selector <- renderUI({
    req(raw_data())
    if (is.null(input$sel_interv) || length(input$sel_interv) == 0) {
      return(div(class = "text-muted", "Select at least one intervention number to view the linked ICD codes."))
    }
    allowed_icd <- raw_data() %>%
      dplyr::filter(`Intervention Number` %in% input$sel_interv) %>%
      dplyr::distinct(Final_Code) %>%
      dplyr::arrange(Final_Code) %>%
      dplyr::pull(Final_Code)
    if (length(allowed_icd) == 0) {
      return(div(class = "text-muted", "No ICD codes are available for the selected intervention(s)."))
    }
    tagList(
      div(style = "max-height:200px; overflow-y:auto;",
          checkboxGroupInput("sel_icd", NULL, choices = allowed_icd)),
      div(style = "margin-top:5px;",
          actionLink("select_all_icd", paste("Select all (", length(allowed_icd), ")")),
          " | ", actionLink("clear_all_icd", "Clear"))
    )
  })
  
  observeEvent(input$select_all_icd, {
    allowed_icd <- raw_data() %>%
      dplyr::filter(`Intervention Number` %in% input$sel_interv) %>%
      dplyr::distinct(Final_Code) %>%
      dplyr::arrange(Final_Code) %>%
      dplyr::pull(Final_Code)
    updateCheckboxGroupInput(session, "sel_icd", selected = allowed_icd)
  })
  
  observeEvent(input$clear_all_icd, {
    updateCheckboxGroupInput(session, "sel_icd", selected = character(0))
  })
  
  # ---------- Filter rows ----------
  selected_rows <- eventReactive(input$compute, {
    df <- raw_data()
    validate(need(!is.null(input$sel_interv) && length(input$sel_interv) > 0,
                  "Select at least one intervention."))
    validate(need(!is.null(input$sel_icd) && length(input$sel_icd) > 0,
                  "Select at least one ICD code linked to the chosen intervention(s)."))
    
    selected <- trimws(as.character(input$sel_interv))
    selected_icd <- trimws(as.character(input$sel_icd))
    
    df_filtered <- df %>%
      dplyr::filter(`Intervention Number` %in% selected,
                    Final_Code %in% selected_icd)
    
    validate(need(nrow(df_filtered) > 0, "No rows match your intervention and ICD selection."))
    
    showNotification(
      paste("Found", nrow(df_filtered), "rows for",
            length(unique(df_filtered$`Intervention Number`)), "intervention(s) and",
            length(unique(df_filtered$Final_Code)), "unique ICD code(s)."),
      type = "message", duration = 3
    )
    df_filtered
  })
  
  # ---------- Compute summary & ranks ----------
  summary_data <- reactive({
    sel <- selected_rows()
    df <- raw_data()
    
    # 1. Sum mortality/morbidity per ICD code across all selected rows
    code_summary <- sel %>%
      dplyr::group_by(Final_Code) %>%
      dplyr::summarise(
        Disease = dplyr::first(Disease),
        mort_sum = sum(`mortality/deaths`, na.rm = TRUE),
        morb_sum = sum(`morbidity/cases`, na.rm = TRUE),
        .groups = "drop"
      )
    
    # 2. Internal ranks (within the selected set)
    code_summary <- code_summary %>%
      dplyr::mutate(
        rank_mort_int = rank(-mort_sum, ties.method = "min"),
        rank_morb_int = rank(-morb_sum, ties.method = "min")
      )
    
    # 3. Global ranks: compare selected totals against per-code totals from entire dataset
    global_totals <- df %>%
      dplyr::group_by(Final_Code) %>%
      dplyr::summarise(
        total_mort = sum(`mortality/deaths`, na.rm = TRUE),
        total_morb = sum(`morbidity/cases`, na.rm = TRUE),
        .groups = "drop"
      )
    
    code_summary <- code_summary %>%
      dplyr::left_join(global_totals, by = "Final_Code") %>%
      dplyr::mutate(
        global_rank_mort = rank(-total_mort, ties.method = "min"),
        global_rank_morb = rank(-total_morb, ties.method = "min")
      )
    
    # 4. Total selected mortality/morbidity (sum over all selected rows)
    total_mort <- sum(sel$`mortality/deaths`, na.rm = TRUE)
    total_morb <- sum(sel$`morbidity/cases`, na.rm = TRUE)
    
    # 5. Global rank of the total selected against all distinct ICD codes
    total_distinct_codes <- dplyr::n_distinct(df$Final_Code)
    mort_rank <- sum(global_totals$total_mort > total_mort, na.rm = TRUE) + 1
    morb_rank <- sum(global_totals$total_morb > total_morb, na.rm = TRUE) + 1
    
    # 6. Intervention-level summary (per intervention)
    intervention_summary <- sel %>%
      dplyr::group_by(`Intervention Number`, `Intervention name`) %>%
      dplyr::summarise(
        matched_icd_codes = paste(sort(unique(Final_Code)), collapse = ", "),
        matched_icd_count = dplyr::n_distinct(Final_Code),
        total_mortality = sum(`mortality/deaths`, na.rm = TRUE),
        total_morbidity = sum(`morbidity/cases`, na.rm = TRUE),
        spectrum_score = total_mortality + total_morbidity,
        .groups = "drop"
      ) %>%
      dplyr::arrange(dplyr::desc(spectrum_score), dplyr::desc(matched_icd_count), `Intervention Number`) %>%
      dplyr::mutate(rank = dplyr::row_number())
    
    # 7. Compact summary table for display
    summary_tbl <- tibble::tibble(
      Metric = c(
        "mortality ranking",
        "morbidity ranking",
        "mortality/deaths (summed)",
        "morbidity/cases (summed)",
        "Total distinct ICD codes in dataset"
      ),
      Value = c(
        paste0(mort_rank, " out of ", total_distinct_codes),
        paste0(morb_rank, " out of ", total_distinct_codes),
        format(total_mort, big.mark = ","),
        format(total_morb, big.mark = ","),
        format(total_distinct_codes, big.mark = ",")
      )
    )
    
    list(
      code_summary = code_summary,
      intervention_summary = intervention_summary,
      total_mort = total_mort,
      total_morb = total_morb,
      n_codes = nrow(code_summary),
      n_rows = nrow(sel),
      mort_rank = mort_rank,
      morb_rank = morb_rank,
      total_distinct_codes = total_distinct_codes,
      summary_tbl = summary_tbl
    )
  })
  
  # ---------- Value boxes ----------
  output$value_boxes <- renderUI({
    sd <- summary_data()
    layout_column_wrap(
      width = 1/4,
      value_box(
        "Mortality ranking",
        paste0("#", sd$mort_rank, " out of ", format(sd$total_distinct_codes, big.mark = ",")),
        showcase = bs_icon("trophy"),
        theme = value_box_theme(bg = "#fe7501", fg = "white")
      ),
      value_box(
        "Morbidity ranking",
        paste0("#", sd$morb_rank, " out of ", format(sd$total_distinct_codes, big.mark = ",")),
        showcase = bs_icon("trophy"),
        theme = value_box_theme(bg = "#27aae1", fg = "white")
      ),
      value_box(
        "Mortality / Deaths",
        format(sd$total_mort, big.mark = ","),
        showcase = bs_icon("heart-pulse"),
        theme = value_box_theme(bg = "#fe7501", fg = "white")
      ),
      value_box(
        "Morbidity / Cases",
        format(sd$total_morb, big.mark = ","),
        showcase = bs_icon("clipboard2-pulse"),
        theme = value_box_theme(bg = "#27aae1", fg = "white")
      )
    )
  })
  
  # ---------- Selected rows table ----------
  selected_table_data <- reactive({
    selected_rows() %>%
      dplyr::select(
        Final_Code, Disease, `Intervention Number`, `Intervention name`,
        `mortality/deaths`, `morbidity/cases`
      )
  })
  
  output$selected_table <- renderDT({
    datatable(selected_table_data(), options = list(scrollX = TRUE, pageLength = 10),
              class = "display stripe hover compact")
  })
  
  # ---------- Intervention rank / ICD summary table ----------
  output$intervention_summary_table <- renderTable({
    sd <- summary_data()
    sd$intervention_summary %>%
      dplyr::mutate(
        total_mortality = format(total_mortality, big.mark = ","),
        total_morbidity = format(total_morbidity, big.mark = ","),
        spectrum_score = round(spectrum_score, 2)
      ) %>%
      dplyr::select(rank, `Intervention Number`, `Intervention name`,
                    matched_icd_count, matched_icd_codes,
                    total_mortality, total_morbidity, spectrum_score) %>%
      dplyr::rename(
        Rank = rank,
        `Matched ICD count` = matched_icd_count,
        `ICD codes` = matched_icd_codes,
        `Total mortality` = total_mortality,
        `Total morbidity` = total_morbidity,
        `Spectrum score` = spectrum_score
      )
  }, striped = TRUE, bordered = TRUE, hover = TRUE, width = "100%")
  
  # ---------- Summary table ----------
  output$summary_table <- renderTable({
    summary_data()$summary_tbl
  }, striped = TRUE, bordered = TRUE, hover = TRUE, width = "100%")
  
  # ---------- Full dataset ----------
  output$full_table <- renderDT({
    req(raw_data())
    datatable(raw_data(), options = list(scrollX = TRUE, pageLength = 15),
              class = "display stripe hover compact")
  })
  
  # ---------- Downloads ----------
  output$dl_rows_csv <- downloadHandler(
    filename = function() paste0("selected_rows_", Sys.Date(), ".csv"),
    content = function(file) write.csv(selected_table_data(), file, row.names = FALSE)
  )
  output$dl_rows_xlsx <- downloadHandler(
    filename = function() paste0("selected_rows_", Sys.Date(), ".xlsx"),
    content = function(file) write_xlsx(selected_table_data(), file)
  )
  output$dl_summary_csv <- downloadHandler(
    filename = function() paste0("code_summary_", Sys.Date(), ".csv"),
    content = function(file) write.csv(summary_data()$code_summary, file, row.names = FALSE)
  )
  output$dl_summary_xlsx <- downloadHandler(
    filename = function() paste0("code_summary_", Sys.Date(), ".xlsx"),
    content = function(file) write_xlsx(summary_data()$code_summary, file)
  )
  output$dl_intervention_csv <- downloadHandler(
    filename = function() paste0("intervention_summary_", Sys.Date(), ".csv"),
    content = function(file) write.csv(summary_data()$intervention_summary, file, row.names = FALSE)
  )
  output$dl_intervention_xlsx <- downloadHandler(
    filename = function() paste0("intervention_summary_", Sys.Date(), ".xlsx"),
    content = function(file) write_xlsx(summary_data()$intervention_summary, file)
  )
}

shinyApp(ui, server)