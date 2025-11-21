library(shiny)
library(shinyjs)
library(DT)
library(openxlsx2)

ui <- fluidPage(
  useShinyjs(),
  
  tags$head(
    tags$style(HTML("
      body {
        font-family: 'Segoe UI', Tahoma, sans-serif;
        color: #2C3E50;
        background-color: #F8F9FA;
      }
      .main-title {
        color: #1E88E5;
        border-bottom: 3px solid #1E88E5;
        padding-bottom: 10px;
        margin-bottom: 30px;
      }
      .section-box {
        background-color: white;
        padding: 25px;
        border-radius: 8px;
        box-shadow: 0 2px 4px rgba(0,0,0,0.1);
        margin-bottom: 20px;
      }
      .section-title {
        color: #1E88E5;
        margin-top: 0;
      }
      .subsection-title {
        color: #42A5F5;
      }
      .btn-primary {
        background-color: #1E88E5 !important;
        border-color: #1E88E5 !important;
      }
      .btn-warning {
        background-color: #FF9800 !important;
        border-color: #FF9800 !important;
      }
      .btn-success {
        background-color: #4CAF50 !important;
        border-color: #4CAF50 !important;
      }
      .form-control {
        font-size: 14px;
      }
    "))
  ),
  
  div(class = "container-fluid",
      h1("SRM QuickTool", class = "main-title"),
      
      # SECTION 1: Service Selection
      div(class = "section-box",
          h2("Section 1: Select Service Type", class = "section-title"),
          p("First, choose between Hartwell or CAB services:"),
          div(class = "service-select",
              selectInput("service_category", "Service Category *",
                          choices = c("Select category..." = "", 
                                      "Hartwell Services" = "hartwell",
                                      "CAB Services" = "cab"))
          ),
          
          conditionalPanel(
            condition = "input.service_category == 'hartwell'",
            h4("Select Hartwell Service(s):", class = "subsection-title"),
            checkboxGroupInput("hartwell_services", NULL,
                               choices = c("Illumina Short Read Sequencing" = "illumina",
                                           "PacBio Long Read Sequencing" = "pacbio",
                                           "Custom Genotyping (PowerPlex STR)" = "genotyping",
                                           "Mapping and Methylation (CACT Genotyping)" = "mapping"))
          ),
          
          conditionalPanel(
            condition = "input.service_category == 'cab'",
            h4("Select CAB Service(s):", class = "subsection-title"),
            checkboxGroupInput("cab_services", NULL,
                               choices = c("CAB Epigenetics - CHIPSEQ, CutRUN, CutTag" = "chipseq",
                                           "CAB Epigenetics - ATACSEQ" = "atacseq",
                                           "CAB Epigenetics - WGBS" = "wgbs",
                                           "CAB Epigenetics - DiffPeak" = "diffpeak",
                                           "CAB Epigenetics - HiC, HiCHIP, PLACSeq, CaptureC" = "hic",
                                           "CAB Epigenetics - MethylationArray" = "methylation",
                                           "CAB Transcriptomics - one variable" = "trans_onevar",
                                           "CAB Transcriptomics - paired design" = "trans_paired",
                                           "CAB Transcriptomics - multiple-Batch" = "trans_multibatch",
                                           "CAB Transcriptomics - multi-factor" = "trans_multifactor",
                                           "CAB Transcriptomics - longitudinal study" = "trans_longitudinal"))
          )
      ),
      
      # SECTION 2: Order-Level Information
      conditionalPanel(
        condition = "input.service_category != ''",
        div(class = "section-box",
            h2("Section 2: Order-Level Information", class = "section-title"),
            p("These fields apply to ALL samples in this order:"),
            
            fluidRow(
              column(12,
                     selectInput("lab_config", "Load Lab Configuration (Optional)",
                                 choices = c("None - Manual Entry" = "none",
                                             "Baker Group - RNA-seq Mouse" = "bakergrp",
                                             "Einstein Group - RNA-seq Mouse" = "einsteingrp"),
                                 width = "100%"),
                     p(em("Select a lab configuration to auto-fill fields below, or choose 'None' to enter manually."))
              )
            ),
            
            hr(),
            
            fluidRow(
              column(4, selectInput("human_derived_sample", "Is this a Human Derived Sample?",
                                    choices = c("Yes", "No"), selected = "No", width = "100%")),
              column(4, selectInput("submission_material", "Submission Material",
                                    choices = c("Nucleic Acid for Prep and Sequencing",
                                                "User Made Libraries to be Sequenced"), width = "100%")),
              column(4, selectInput("xenograft", "Xenograft", choices = c("Yes", "No"), width = "100%"))
            ),
            fluidRow(
              column(12, selectInput("application", "Application",
                                     choices = c("10XsNucRNAseq","10XscRNAseq","10XscVDJ","10XVisium",
                                                 "10x Other workflows","4C","ATACseq","Amplicon","Bisulfite",
                                                 "CRISPR","CUT&RUN","CUT&Tag","ChIP-seq","EM-seq","Exome-seq",
                                                 "GeoMx_DSP","Hi C","Hi ChIP","Kapa Hyper","Methylome human only",
                                                 "Nextera XT","RNA-seq Low Input","RNA-seq Stranded mRNA",
                                                 "RNA-seq Total Stranded","TCRseq","SLAMseq","Tagged Amplicon",
                                                 "Targeted Resequencing","Whole Genome","gRNA","miRNA-seq"), width = "100%"))
            ),
            
            h4("Sequencing Parameters", class = "subsection-title"),
            fluidRow(
              column(6, selectInput("illumina_sequencer", "Illumina Sequencer",
                                    choices = c("NovaSeq", "MiSeq", "NextSeq"), width = "100%")),
              column(6, selectInput("run_type", "Run Type", 
                                    choices = c("Default for Selected Application", "Paired End", "Single End"), width = "100%"))
            ),
            fluidRow(
              column(6, selectInput("read_length", "Read Length", 
                                    choices = c("50 bps", "75 bps", "100 bps", "150 bps", "250 bps", "300 bps"), width = "100%")),
              column(6, selectInput("molecules_sequenced", "Molecules Sequenced",
                                    choices = c("Default for Selected Application","Custom-Must specify in comments"), width = "100%"))
            ),
            
            h4("Reference Information", class = "subsection-title"),
            fluidRow(
              column(6, selectInput("reference_genome", "Reference Genome",
                                    choices = c("mouse","human","Drosophila","zebrafish","Ferret","Brown Rat",
                                                "Human-rDNA","Human-D.melanogaster","Human-E.coli","Human-M.musculus",
                                                "Human-S.cerevisiae","Mouse-rDNA","Mouse-D.melanogaster","Mouse-E.coli",
                                                "Mouse-GFP-mCherry","Mouse-S.cerevisiae","other"), width = "100%")),
              column(6, textInput("specify_reference_genome", "Specify Reference Genome", value = " ", width = "100%"))
            )
        )
      ),
      
      # SECTION 3: Sample-Specific Information
      conditionalPanel(
        condition = "input.service_category != ''",
        div(class = "section-box",
            h2("Section 3: Sample-Specific Information", class = "section-title"),
            p("Choose how you want to enter sample-specific information:"),
            
            tabsetPanel(id = "input_method",
                        tabPanel("Individual Entry", br(),
                                 p("Enter one sample at a time with full details:"),
                                 
                                 fluidRow(
                                   column(6, textInput("sample_name", "Sample Name", value = "SAMPLE001", width = "100%"))
                                 ),
                                 
                                 h4("Sample Details", class = "subsection-title"),
                                 fluidRow(
                                   column(4, numericInput("sj_tissue_bank", "SJ Tissue Bank", value = NA, width = "100%")),
                                   column(4, numericInput("sjuid", "SJUID", value = NA, width = "100%")),
                                   column(4, textInput("alternative", "Alternative #", value = "", width = "100%"))
                                 ),
                                 fluidRow(
                                   column(12, textAreaInput("user_comments", "User Comments", value = "", rows = 4, width = "100%"))
                                 ),
                                 
                                 div(style = "text-align: center; margin-top: 20px;",
                                     actionButton("submit_form", "Submit Sample", class = "btn btn-primary", icon = icon("check"))
                                 )
                        ),
                        
                        tabPanel("Bulk List", br(),
                                 p("Paste sample names (one per line or comma-separated):"),
                                 textAreaInput("bulk_list", NULL, rows = 10, 
                                               placeholder = "SAMPLE001\nSAMPLE002\nSAMPLE003\nor\nSAMPLE001, SAMPLE002, SAMPLE003"),
                                 actionButton("process_bulk", "Add All to Table", class = "btn btn-primary")
                        ),
                        
                        tabPanel("File Upload", br(),
                                 fileInput("file_upload", "Upload CSV or Excel file",
                                           accept = c(".csv", ".xlsx", ".xls")),
                                 p("File should contain sample information columns. Additional columns will be preserved."),
                                 actionButton("process_file", "Add File to Table", class = "btn btn-primary")
                        ),
                        
                        tabPanel("Table Entry", br(),
                                 p("Create and edit a table directly:"),
                                 numericInput("num_rows", "Number of rows to create:", value = 5, min = 1, max = 96, width = "200px"),
                                 actionButton("create_table", "Create Empty Table", class = "btn btn-primary"),
                                 br(), br(),
                                 p("(Edit cells directly in the table below)"),
                                 DTOutput("editable_table"),
                                 br(),
                                 actionButton("submit_table", "Submit Table", class = "btn btn-primary")
                        )
            )
        )
      ),
      
      # SECTION 4: Display Tables
      conditionalPanel(
        condition = "input.service_category != ''",
        div(class = "section-box",
            h2("Section 4: Current Samples in Order", class = "section-title"),
            p(strong("Preview: These are the samples that will be exported to Excel")),
            verbatimTextOutput("submission_status"),
            uiOutput("all_service_tables"),
            br(),
            div(style = "background-color: #E3F2FD; padding: 15px; border-radius: 5px; margin-bottom: 15px;",
                h4("Export Information", style = "color: #1E88E5; margin-top: 0;"),
                p(strong("The downloaded Excel file will contain all columns shown in the tables above, including:")),
                uiOutput("export_columns_info")
            ),
            fluidRow(
              column(4, actionButton("clear_samples", "Clear All Samples", class = "btn btn-warning")),
              column(4, actionButton("clear_data", "Clear All Data", icon = icon("trash"), class = "btn btn-warning")),
              column(4, downloadButton("download_order", "Download Order", class = "btn btn-success"))
            )
        )
      )
  )
)

server <- function(input, output, session) {
  disable("download_order")
  disable("clear_data")
  
  well_counter <- reactiveVal(1)
  
  generate_well_location <- function(position) {
    if (position > 96) {
      return("MAX_96_REACHED")
    }
    row_names <- LETTERS[1:8]
    col <- ceiling(position / 8)
    row <- ((position - 1) %% 8) + 1
    return(paste0(row_names[row], sprintf("%02d", col)))
  }
  
  samples_by_service <- reactiveValues()
  
  all_data <- reactiveValues(
    illumina = data.frame(),
    pacbio = data.frame(),
    powerplex = data.frame(),
    cact = data.frame()
  )
  
  editable_data <- reactiveVal(data.frame())
  
  selected_services <- reactive({
    if (input$service_category == "hartwell") {
      return(input$hartwell_services)
    } else if (input$service_category == "cab") {
      return(input$cab_services)
    }
    return(NULL)
  })
  
  get_next_well <- function(sample_number) {
    if (sample_number > 94) return(paste0("OVERFLOW_", sample_number))
    row <- ((sample_number - 1) %% 8) + 1
    col <- ceiling(sample_number / 8)
    row_letter <- LETTERS[row]
    col_number <- sprintf("%02d", col)
    return(paste0(row_letter, col_number))
  }
  
  # Load lab configuration
  observeEvent(input$lab_config, {
    if (input$lab_config == "none") {
      return()
    }
    
    tryCatch({
      # Define the configuration file path based on selection
      config_file <- switch(input$lab_config,
                            "bakergrp" = "bakergrp_RNAseq_defaults.csv",
                            "einsteingrp" = "einsteingrp_RNAseq_defaults.csv",
                            NULL)
      
      if (is.null(config_file) || !file.exists(config_file)) {
        showNotification(paste("Configuration file not found:", config_file), type = "warning")
        return()
      }
      
      # Load the configuration CSV (no headers, 2 rows)
      config_data <- read.csv(config_file, header = FALSE, stringsAsFactors = FALSE)
      
      if (nrow(config_data) < 2) {
        showNotification("Invalid configuration file format", type = "error")
        return()
      }
      
      # Row 1 contains column names, Row 2 contains values
      col_names <- as.character(config_data[1, ])
      col_values <- as.character(config_data[2, ])
      
      # Create a named vector for easier lookup
      config_map <- setNames(col_values, col_names)
      
      # Auto-fill fields based on column names from the configuration
      # Map the Excel column names to the Shiny input IDs
      
      if ("Is this a Human Derived Sample?" %in% names(config_map) && !is.na(config_map["Is this a Human Derived Sample?"])) {
        updateSelectInput(session, "human_derived_sample", selected = config_map["Is this a Human Derived Sample?"])
      }
      
      if ("Submission Material" %in% names(config_map) && !is.na(config_map["Submission Material"])) {
        updateSelectInput(session, "submission_material", selected = config_map["Submission Material"])
      }
      
      if ("Xenograft?" %in% names(config_map) && !is.na(config_map["Xenograft?"])) {
        updateSelectInput(session, "xenograft", selected = config_map["Xenograft?"])
      }
      
      if ("Application" %in% names(config_map) && !is.na(config_map["Application"])) {
        updateSelectInput(session, "application", selected = config_map["Application"])
      }
      
      if ("Illumina Sequencer" %in% names(config_map) && !is.na(config_map["Illumina Sequencer"])) {
        updateSelectInput(session, "illumina_sequencer", selected = config_map["Illumina Sequencer"])
      }
      
      if ("Run Type" %in% names(config_map) && !is.na(config_map["Run Type"])) {
        updateSelectInput(session, "run_type", selected = config_map["Run Type"])
      }
      
      if ("Read Length" %in% names(config_map) && !is.na(config_map["Read Length"])) {
        updateSelectInput(session, "read_length", selected = config_map["Read Length"])
      }
      
      if ("Molecules Sequenced" %in% names(config_map) && !is.na(config_map["Molecules Sequenced"])) {
        updateSelectInput(session, "molecules_sequenced", selected = config_map["Molecules Sequenced"])
      }
      
      if ("Reference Genome" %in% names(config_map) && !is.na(config_map["Reference Genome"])) {
        updateSelectInput(session, "reference_genome", selected = config_map["Reference Genome"])
      }
      
      if ("Please specify Reference Genome" %in% names(config_map) && !is.na(config_map["Please specify Reference Genome"])) {
        updateTextInput(session, "specify_reference_genome", value = config_map["Please specify Reference Genome"])
      }
      
      showNotification(paste("Lab configuration loaded:", input$lab_config), type = "message")
    }, error = function(e) {
      showNotification(paste("Error loading configuration:", e$message), type = "error")
    })
  })
  
  # Submit form handler (Individual Entry)
  observeEvent(input$submit_form, {
    current_well <- generate_well_location(well_counter())
    
    if (current_well == "MAX_96_REACHED") {
      showNotification("Maximum of 96 wells reached!", type = "error")
      return()
    }
    
    new_illumina <- data.frame(
      Well_Location = current_well,
      Sample_Name = input$sample_name,
      Human_Derived = input$human_derived_sample,
      SJ_Tissue_Bank = ifelse(is.na(input$sj_tissue_bank), "", as.character(input$sj_tissue_bank)),
      SJUID = ifelse(is.na(input$sjuid), "", as.character(input$sjuid)),
      Alternative = input$alternative,
      Submission_Material = input$submission_material,
      Xenograft = input$xenograft,
      Application = input$application,
      Illumina_Sequencer = input$illumina_sequencer,
      Run_Type = input$run_type,
      Read_Length = input$read_length,
      Molecules_Sequenced = input$molecules_sequenced,
      Reference_Genome = input$reference_genome,
      Specify_Reference_Genome = input$specify_reference_genome,
      User_Comments = input$user_comments,
      stringsAsFactors = FALSE
    )
    
    new_pacbio <- data.frame(
      Well_Number_Well_Location = current_well,
      Sample_Name = input$sample_name,
      Is_this_a_Human_Derived_Sample = input$human_derived_sample,
      SJ_Tissue_Bank = ifelse(is.na(input$sj_tissue_bank), "", as.character(input$sj_tissue_bank)),
      Sample_SJUID = ifelse(is.na(input$sjuid), "", as.character(input$sjuid)),
      Alternative_ID = input$alternative,
      Application = input$application,
      Reference_Genome = input$reference_genome,
      User_Comments = input$user_comments,
      Size_of_Amplicon_bp = "",
      Input_Material = "",
      Purification_Method = "",
      stringsAsFactors = FALSE
    )
    
    new_powerplex <- data.frame(
      Well_Number_Well_Location = current_well,
      Sample_Name = input$sample_name,
      Is_this_a_Human_Derived_Sample = input$human_derived_sample,
      SJ_Tissue_Bank = ifelse(is.na(input$sj_tissue_bank), "", as.character(input$sj_tissue_bank)),
      Sample_SJUID = ifelse(is.na(input$sjuid), "", as.character(input$sjuid)),
      Alternative_ID = input$alternative,
      User_Comments = input$user_comments,
      Analysis = "",
      stringsAsFactors = FALSE
    )
    
    new_cact <- data.frame(
      Well_Number_Well_Location = current_well,
      Sample_Name = input$sample_name,
      Is_this_a_Human_Derived_Sample = input$human_derived_sample,
      SJ_Tissue_Bank = ifelse(is.na(input$sj_tissue_bank), "", as.character(input$sj_tissue_bank)),
      Sample_SJUID = ifelse(is.na(input$sjuid), "", as.character(input$sjuid)),
      Alternative_ID = input$alternative,
      Array = "",
      DNA_Sample_Type = "",
      stringsAsFactors = FALSE
    )
    
    all_data$illumina <- rbind(all_data$illumina, new_illumina)
    all_data$pacbio <- rbind(all_data$pacbio, new_pacbio)
    all_data$powerplex <- rbind(all_data$powerplex, new_powerplex)
    all_data$cact <- rbind(all_data$cact, new_cact)
    
    output$submission_status <- renderText({
      paste("✓ Submission", nrow(all_data$illumina), "added successfully at", Sys.time(),
            "\n✓ Total submissions: Illumina:", nrow(all_data$illumina), 
            "| PacBio:", nrow(all_data$pacbio),
            "| PowerPlex:", nrow(all_data$powerplex),
            "| CACT:", nrow(all_data$cact))
    })
    
    well_counter(well_counter() + 1)
    updateTextInput(session, "sample_name", value = "SAMPLE001")
    updateTextAreaInput(session, "user_comments", value = "")
    
    enable("download_order")
    enable("clear_data")
  })
  
  # Bulk list handler
  observeEvent(input$process_bulk, {
    req(input$bulk_list)
    
    sample_ids <- unlist(strsplit(input$bulk_list, "[,\n]"))
    sample_ids <- trimws(sample_ids)
    sample_ids <- sample_ids[sample_ids != ""]
    
    if (length(sample_ids) == 0) {
      showNotification("No sample IDs found", type = "error")
      return()
    }
    
    if (well_counter() + length(sample_ids) - 1 > 96) {
      showNotification("Not enough wells available. Maximum is 96 wells.", type = "error")
      return()
    }
    
    well_locations <- sapply(seq_along(sample_ids), function(i) {
      generate_well_location(well_counter() + i - 1)
    })
    
    new_samples <- data.frame(
      Well_Location = well_locations,
      Sample_Name = sample_ids,
      Human_Derived = input$human_derived_sample,
      SJ_Tissue_Bank = "",
      SJUID = "",
      Alternative = "",
      Submission_Material = input$submission_material,
      Xenograft = input$xenograft,
      Application = input$application,
      Illumina_Sequencer = input$illumina_sequencer,
      Run_Type = input$run_type,
      Read_Length = input$read_length,
      Molecules_Sequenced = input$molecules_sequenced,
      Reference_Genome = input$reference_genome,
      Specify_Reference_Genome = input$specify_reference_genome,
      User_Comments = "",
      stringsAsFactors = FALSE
    )
    
    all_data$illumina <- rbind(all_data$illumina, new_samples)
    
    well_counter(well_counter() + length(sample_ids))
    
    showNotification(paste(length(sample_ids), "samples added!"), type = "message")
    updateTextAreaInput(session, "bulk_list", value = "")
    enable("download_order")
    enable("clear_data")
  })
  
  # File upload handler
  observeEvent(input$process_file, {
    req(input$file_upload)
    
    file_path <- input$file_upload$datapath
    file_ext <- tools::file_ext(input$file_upload$name)
    
    tryCatch({
      if (file_ext == "csv") {
        uploaded <- read.csv(file_path, stringsAsFactors = FALSE)
      } else if (file_ext %in% c("xlsx", "xls")) {
        uploaded <- wb_to_df(wb_load(file_path))
      } else {
        showNotification("Unsupported file type", type = "error")
        return()
      }
      
      num_samples <- nrow(uploaded)
      
      if (well_counter() + num_samples - 1 > 96) {
        showNotification("Not enough wells available. Maximum is 96 wells.", type = "error")
        return()
      }
      
      well_locations <- sapply(1:num_samples, function(i) {
        generate_well_location(well_counter() + i - 1)
      })
      
      if (!"Well_Location" %in% names(uploaded)) {
        uploaded$Well_Location <- well_locations
      }
      
      # Add order-level fields if not present
      if (!"Submission_Material" %in% names(uploaded)) {
        uploaded$Submission_Material <- input$submission_material
      }
      if (!"Xenograft" %in% names(uploaded)) {
        uploaded$Xenograft <- input$xenograft
      }
      if (!"Application" %in% names(uploaded)) {
        uploaded$Application <- input$application
      }
      if (!"Illumina_Sequencer" %in% names(uploaded)) {
        uploaded$Illumina_Sequencer <- input$illumina_sequencer
      }
      if (!"Run_Type" %in% names(uploaded)) {
        uploaded$Run_Type <- input$run_type
      }
      if (!"Read_Length" %in% names(uploaded)) {
        uploaded$Read_Length <- input$read_length
      }
      if (!"Molecules_Sequenced" %in% names(uploaded)) {
        uploaded$Molecules_Sequenced <- input$molecules_sequenced
      }
      if (!"Reference_Genome" %in% names(uploaded)) {
        uploaded$Reference_Genome <- input$reference_genome
      }
      if (!"Specify_Reference_Genome" %in% names(uploaded)) {
        uploaded$Specify_Reference_Genome <- input$specify_reference_genome
      }
      if (!"Human_Derived" %in% names(uploaded)) {
        uploaded$Human_Derived <- input$human_derived_sample
      }
      
      all_data$illumina <- rbind(all_data$illumina, uploaded)
      
      well_counter(well_counter() + num_samples)
      
      showNotification(paste(num_samples, "samples uploaded!"), type = "message")
      enable("download_order")
      enable("clear_data")
    }, error = function(e) {
      showNotification(paste("Error reading file:", e$message), type = "error")
    })
  })
  
  # Create table handler
  observeEvent(input$create_table, {
    req(input$num_rows)
    
    num_rows <- min(input$num_rows, 96 - well_counter() + 1)
    
    if (num_rows <= 0) {
      showNotification("Maximum of 96 wells reached!", type = "error")
      return()
    }
    
    well_locations <- sapply(1:num_rows, function(i) {
      generate_well_location(well_counter() + i - 1)
    })
    
    new_table <- data.frame(
      Well_Location = well_locations,
      Sample_Name = rep("", num_rows),
      SJ_Tissue_Bank = rep("", num_rows),
      SJUID = rep("", num_rows),
      Alternative = rep("", num_rows),
      User_Comments = rep("", num_rows),
      stringsAsFactors = FALSE
    )
    
    editable_data(new_table)
  })
  
  # Render editable table
  output$editable_table <- renderDT({
    req(nrow(editable_data()) > 0)
    datatable(editable_data(),
              editable = TRUE,
              options = list(pageLength = 10, scrollX = TRUE),
              rownames = FALSE)
  })
  
  # Handle edits to table
  observeEvent(input$editable_table_cell_edit, {
    info <- input$editable_table_cell_edit
    i <- info$row
    j <- info$col + 1
    v <- info$value
    
    current_data <- editable_data()
    current_data[i, j] <- v
    editable_data(current_data)
  })
  
  # Submit table handler
  observeEvent(input$submit_table, {
    req(nrow(editable_data()) > 0)
    
    table_data <- editable_data()
    
    # Add order-level fields to each row
    table_data$Human_Derived <- input$human_derived_sample
    table_data$Submission_Material <- input$submission_material
    table_data$Xenograft <- input$xenograft
    table_data$Application <- input$application
    table_data$Illumina_Sequencer <- input$illumina_sequencer
    table_data$Run_Type <- input$run_type
    table_data$Read_Length <- input$read_length
    table_data$Molecules_Sequenced <- input$molecules_sequenced
    table_data$Reference_Genome <- input$reference_genome
    table_data$Specify_Reference_Genome <- input$specify_reference_genome
    
    all_data$illumina <- rbind(all_data$illumina, table_data)
    
    well_counter(well_counter() + nrow(table_data))
    
    editable_data(data.frame())
    
    showNotification(paste(nrow(table_data), "samples from table added!"), type = "message")
    enable("download_order")
    enable("clear_data")
  })
  
  # Display tables
  output$all_service_tables <- renderUI({
    services <- selected_services()
    req(services)
    
    tables <- list()
    
    # Only show tables for selected services
    if ("illumina" %in% services && nrow(all_data$illumina) > 0) {
      tables <- c(tables, list(
        tagList(
          h4("Illumina Sequencing", class = "subsection-title"),
          p(paste("Samples:", nrow(all_data$illumina))),
          DTOutput("table_illumina"),
          hr()
        )
      ))
    }
    
    if ("pacbio" %in% services && nrow(all_data$pacbio) > 0) {
      tables <- c(tables, list(
        tagList(
          h4("PacBio Long Read", class = "subsection-title"),
          p(paste("Samples:", nrow(all_data$pacbio))),
          DTOutput("table_pacbio"),
          hr()
        )
      ))
    }
    
    if ("genotyping" %in% services && nrow(all_data$powerplex) > 0) {
      tables <- c(tables, list(
        tagList(
          h4("PowerPlex STR", class = "subsection-title"),
          p(paste("Samples:", nrow(all_data$powerplex))),
          DTOutput("table_powerplex"),
          hr()
        )
      ))
    }
    
    if ("mapping" %in% services && nrow(all_data$cact) > 0) {
      tables <- c(tables, list(
        tagList(
          h4("CACT Genotyping", class = "subsection-title"),
          p(paste("Samples:", nrow(all_data$cact))),
          DTOutput("table_cact"),
          hr()
        )
      ))
    }
    
    if (length(tables) == 0) {
      return(p("No samples added yet for the selected service(s)."))
    }
    
    do.call(tagList, tables)
  })
  
  # Show export columns information
  output$export_columns_info <- renderUI({
    services <- selected_services()
    req(services)
    
    info_list <- list()
    
    if ("illumina" %in% services) {
      cols <- c("Well_Location", "Sample_Name", "Human_Derived", "SJ_Tissue_Bank", "SJUID", 
                "Alternative", "Submission_Material", "Xenograft", "Application", 
                "Illumina_Sequencer", "Run_Type", "Read_Length", "Molecules_Sequenced", 
                "Reference_Genome", "Specify_Reference_Genome", "User_Comments")
      info_list <- c(info_list, list(
        tags$div(
          tags$strong("Illumina Sequencing columns:"),
          tags$br(),
          tags$em(paste(cols, collapse = ", "))
        ),
        tags$br()
      ))
    }
    
    if ("pacbio" %in% services) {
      cols <- c("Well_Number_Well_Location", "Sample_Name", "Is_this_a_Human_Derived_Sample", 
                "SJ_Tissue_Bank", "Sample_SJUID", "Alternative_ID", "Application", 
                "Reference_Genome", "User_Comments", "Size_of_Amplicon_bp", 
                "Input_Material", "Purification_Method")
      info_list <- c(info_list, list(
        tags$div(
          tags$strong("PacBio Long Read columns:"),
          tags$br(),
          tags$em(paste(cols, collapse = ", "))
        ),
        tags$br()
      ))
    }
    
    if ("genotyping" %in% services) {
      cols <- c("Well_Number_Well_Location", "Sample_Name", "Is_this_a_Human_Derived_Sample", 
                "SJ_Tissue_Bank", "Sample_SJUID", "Alternative_ID", "User_Comments", "Analysis")
      info_list <- c(info_list, list(
        tags$div(
          tags$strong("PowerPlex STR columns:"),
          tags$br(),
          tags$em(paste(cols, collapse = ", "))
        ),
        tags$br()
      ))
    }
    
    if ("mapping" %in% services) {
      cols <- c("Well_Number_Well_Location", "Sample_Name", "Is_this_a_Human_Derived_Sample", 
                "SJ_Tissue_Bank", "Sample_SJUID", "Alternative_ID", "Array", "DNA_Sample_Type")
      info_list <- c(info_list, list(
        tags$div(
          tags$strong("CACT Genotyping columns:"),
          tags$br(),
          tags$em(paste(cols, collapse = ", "))
        )
      ))
    }
    
    do.call(tagList, info_list)
  })
  
  output$table_illumina <- renderDT({
    req(nrow(all_data$illumina) > 0)
    datatable(all_data$illumina,
              options = list(pageLength = 15, scrollX = TRUE, scrollY = "500px"),
              rownames = FALSE)
  })
  
  output$table_pacbio <- renderDT({
    req(nrow(all_data$pacbio) > 0)
    datatable(all_data$pacbio,
              options = list(pageLength = 15, scrollX = TRUE, scrollY = "500px"),
              rownames = FALSE)
  })
  
  output$table_powerplex <- renderDT({
    req(nrow(all_data$powerplex) > 0)
    datatable(all_data$powerplex,
              options = list(pageLength = 15, scrollX = TRUE, scrollY = "500px"),
              rownames = FALSE)
  })
  
  output$table_cact <- renderDT({
    req(nrow(all_data$cact) > 0)
    datatable(all_data$cact,
              options = list(pageLength = 15, scrollX = TRUE, scrollY = "500px"),
              rownames = FALSE)
  })
  
  observeEvent(input$clear_samples, {
    services <- selected_services()
    for (service in services) {
      samples_by_service[[service]] <- data.frame()
    }
    showNotification("All samples cleared", type = "warning")
  })
  
  observeEvent(input$clear_data, {
    all_data$illumina <- data.frame()
    all_data$pacbio <- data.frame()
    all_data$powerplex <- data.frame()
    all_data$cact <- data.frame()
    
    output$submission_status <- renderText({ "" })
    
    well_counter(1)
    
    disable("download_order")
    disable("clear_data")
    
    showNotification("All data cleared successfully!", type = "message", duration = 3)
  })
  
  output$download_order <- downloadHandler(
    filename = function() {
      paste0("Sample_Submission_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(nrow(all_data$illumina) > 0)
      
      library(openxlsx2)
      options("openxlsx2.na.strings" = "")
      
      wb.empty.path <- "SRM2 - Genome Sequencing - Excel Upload - Version 21.xlsx"
      wb.empty <- wb_load(wb.empty.path)
      
      wb1 <- wb_add_data(wb.empty, sheet = "GSF Excel Upload Form", x= all_data$illumina,  dims = "A3")
      
      wb_save(wb1, file, overwrite = TRUE)
    }
  )
}

shinyApp(ui, server)