library("shiny")
library("writexl")
library("bslib")
library("httr")
library("shinyjs")
library("emayili")

`%notin%` <- Negate(`%in%`)

# ==================== ST. JUDE BRANDING ====================
stjude_red <- "#D6001C"
stjude_blue <- "#0066CC"
stjude_navy <- "#003F87"
light_bg <- "#F8F9FA"
light_fg <- "#2C3E50"
card_border <- "#E1E4E8"

app_theme <- bs_theme(
  version    = 5,
  bootswatch = "sandstone",
  bg         = light_bg,
  fg         = light_fg,
  primary    = stjude_blue,
  secondary  = stjude_navy,
  success    = "#28A745",
  danger     = stjude_red,
  font_scale = 0.95,
  "font-family-base" = "'Segoe UI', Tahoma, Geneva, Verdana, sans-serif"
)

# ==================== UNIVERSAL FORM FIELDS ====================
# Same fields used for ALL cores - just a consultation booking form

universal_fields <- list(
  list(type = "text", id = "requester_name", label = "Name *", required = TRUE),
  list(type = "text", id = "requester_email", label = "Email *", required = TRUE),
  list(type = "select", id = "pi_name", label = "PI Name *", required = TRUE),
  list(type = "text", id = "department", label = "Department *", required = TRUE),
  list(type = "text", id = "project_title", label = "Project Title *", required = TRUE),
  list(type = "textarea", id = "project_description", label = "Project Description *", 
       rows = 4, required = TRUE),
  list(type = "date", id = "consult_date", label = "Preferred Consultation Date *", required = TRUE),
  list(type = "date", id = "project_date", label = "Preferred Project Start Date *", required = TRUE),
  list(type = "checkbox", id = "manuscript_revision", label = "Manuscript Revision:",  choices = c("This project involves a manuscript revision."), required = TRUE),
  list(type = "select", id = "consultation_type", label = "Consultation Type *",
       choices = c("", "Initial Consultation", "Follow-up", "Project Planning", "Technical Support"),
       required = TRUE),
  list(type = "textarea", id = "specific_questions", label = "Specific Questions or Needs", 
       rows = 3, required = FALSE)
)

# ==================== ST. JUDE CORES LIST ====================
stjude_cores <- c(
  "Select a core..." = "",
  "Animal Resources Center (ARC)" = "arc",
  "Biorepository" = "biorepository",
  "Biostatistics Shared Resource (BSR)" = "bsr",
  "Cell and Tissue Imaging Center - Electron Microscopy (CTIC-EM)" = "ctic_em",
  "Cell and Tissue Imaging Center - Light Microscopy (CTIC-LM)" = "ctic_lm",
  "Center for Advanced Genome Engineering (CAGE)" = "cage",
  "Center for Applied Bioinformatics (CAB)" = "cab",
  "Center for Bioimage Informatics (CBI)" = "cbi",
  "Center for In Vivo Imaging and Therapeutics (CIVIT)" = "civit",
  "Center for Proteomics and Metabolomics (CPM)" = "cpm",
  "Center for Spatial Omics (CSO)" = "cso",
  "Center for Translational Pharmacology (CTP)" = "ctp",
  "Clinical Biomarkers Laboratory (CBL)" = "cbl",
  "Comparative Pathology Core (CPC)" = "cpc",
  "Cytogenetic Shared Resource (CSR)" = "csr",
  "Flow Cytometry and Cell Sorting Shared Resource (FCCSSR)" = "fccssr",
  "Hartwell Center" = "hartwell",
  "Protein Production Facility (PPF)" = "ppf",
  "St. Jude Vector Laboratory (SJVL)" = "sjvl"
)

# ==================== DYNAMIC FIELD GENERATOR ====================
generate_field <- function(field_config) {
  field_id <- field_config$id
  field_label <- field_config$label
  
  switch(field_config$type,
         "text" = textInput(field_id, field_label, 
                            placeholder = if(is.null(field_config$placeholder)) "" else field_config$placeholder),
         "textarea" = textAreaInput(field_id, field_label, 
                                    placeholder = if(is.null(field_config$placeholder)) "" else field_config$placeholder, 
                                    rows = if(is.null(field_config$rows)) 3 else field_config$rows),
         "numeric" = numericInput(field_id, field_label, 
                                  value = if(is.null(field_config$value)) 1 else field_config$value,
                                  min = if(is.null(field_config$min)) NA else field_config$min,
                                  max = if(is.null(field_config$max)) NA else field_config$max),
         "date" = dateInput(field_id, field_label, value = Sys.Date(), daysofweekdisabled = c(0, 6)),
         "select" = selectInput(field_id, field_label, choices = field_config$choices),
         "radio" = radioButtons(field_id, field_label, choices = field_config$choices, 
                                selected = character(0)),
         "checkbox" = checkboxGroupInput(field_id, field_label, choices = field_config$choices)
  )
}

# ==================== UI ====================
ui <- fluidPage(
  theme = app_theme,
  useShinyjs(),
  
  tags$head(
    tags$style(HTML(sprintf("
      body {
        font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif;
        background-color: %s;
        color: %s;
      }
      .main-header {
        background: linear-gradient(135deg, %s 0%%, %s 100%%);
        color: white;
        padding: 30px 20px;
        margin: -15px -15px 30px -15px;
        border-radius: 0;
        box-shadow: 0 4px 6px rgba(0,0,0,0.1);
      }
      .main-header h2 {
        margin: 0;
        font-weight: 600;
        font-size: 2em;
        letter-spacing: 0.5px;
      }
      .info-card {
        background: white;
        border: 1px solid %s;
        border-left: 4px solid %s;
        border-radius: 8px;
        padding: 20px;
        margin-bottom: 25px;
        box-shadow: 0 2px 4px rgba(0,0,0,0.05);
      }
      .info-card h4 {
        color: %s;
        margin-top: 0;
        margin-bottom: 15px;
        font-weight: 600;
      }
      .info-card ul {
        margin-bottom: 0;
        padding-left: 20px;
      }
      .info-card li {
        margin-bottom: 8px;
        line-height: 1.6;
      }
      .sidebar-panel {
        background: white;
        border-radius: 8px;
        padding: 25px;
        box-shadow: 0 2px 8px rgba(0,0,0,0.08);
      }
      .form-section-title {
        color: %s;
        font-weight: 600;
        font-size: 1.1em;
        margin: 20px 0 15px 0;
        padding-bottom: 8px;
        border-bottom: 2px solid %s;
      }
      .btn-primary {
        background-color: %s !important;
        border-color: %s !important;
        font-weight: 600;
        padding: 12px;
        transition: all 0.3s ease;
      }
      .btn-primary:hover {
        background-color: %s !important;
        transform: translateY(-2px);
        box-shadow: 0 4px 8px rgba(0,102,204,0.3);
      }
      .btn-success {
        background-color: #28A745 !important;
        border-color: #28A745 !important;
        font-weight: 600;
      }
      .results-panel {
        background: white;
        border-radius: 8px;
        padding: 25px;
        box-shadow: 0 2px 8px rgba(0,0,0,0.08);
      }
      .results-panel h4 {
        color: %s;
        font-weight: 600;
        margin-bottom: 20px;
      }
      .table {
        background: white;
      }
      .dark-mode-toggle {
        position: absolute;
        top: 15px;
        right: 15px;
        z-index: 1000;
      }
      .required-note {
        color: %s;
        font-size: 0.9em;
        font-style: italic;
        margin-bottom: 15px;
      }
      hr {
        border-color: %s;
        margin: 25px 0;
      }
      .form-group label {
        font-weight: 500;
        color: %s;
      }
      .alert-text {
        color: %s;
        font-weight: 500;
        margin-bottom: 15px;
      }
    ", light_bg, light_fg, stjude_navy, stjude_blue, card_border, stjude_blue, 
                            stjude_navy, stjude_navy, stjude_blue, stjude_blue, stjude_blue, stjude_navy, 
                            stjude_navy, stjude_red, card_border, light_fg, stjude_red)))
  ),
  
  div(class = "dark-mode-toggle", bslib::input_dark_mode()),
  
  div(class = "main-header",
      h2("St. Jude Shared Resource Consultation Booking"),
      p("Streamlined access to research support services", 
        style = "margin: 10px 0 0 0; font-size: 1.1em; opacity: 0.95;")
  ),
  
  div(class = "info-card",
      h4(icon("info-circle"), " About This Service"),
      p("This consultation booking system provides direct access to St. Jude's specialized Shared Resource Cores. Our expert teams offer comprehensive support for your research projects, from initial planning through execution and analysis."),
      h4(icon("clock"), " What to Expect", style = "margin-top: 20px;"),
      tags$ul(
        tags$li(strong("Response Time:"), " Shared Resource staff will contact you within 2-3 business days"),
        tags$li(strong("Consultation Duration:"), " Initial consultations typically last 30-60 minutes"),
        tags$li(strong("Preparation:"), " Please have your project details and specific questions ready"),
        tags$li(strong("Follow-up:"), " You can request additional consultations as your project progresses")
      )
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      class = "sidebar-panel",
      
      div(class = "form-section-title", icon("flask"), " Core Selection"),
      selectInput("selected_core", "Select Core(s) *", 
                  choices = stjude_cores, 
                  multiple = TRUE,
                  selectize = TRUE),
      div(class = "alert-text", textOutput("alertMessage")),
      
      div(class = "form-section-title", icon("user"), " Requester Information"),
      div(class = "required-note", "* Required fields"),
      
      generate_field(universal_fields[[1]]),  # Name
      generate_field(universal_fields[[2]]),  # Email
      generate_field(universal_fields[[3]]),  # PI Name
      generate_field(universal_fields[[4]]),  # Department
      
      div(class = "form-section-title", icon("microscope"), " Project Details"),
      generate_field(universal_fields[[5]]),  # Project Title
      generate_field(universal_fields[[6]]),  # Project Description
      
      div(class = "form-section-title", icon("calendar"), " Scheduling"),
      generate_field(universal_fields[[7]]),  # Consult Date
      generate_field(universal_fields[[8]]),  # Project Date
      
      div(class = "form-section-title", icon("clipboard-check"), " Additional Information"),
      generate_field(universal_fields[[10]]), # Consultation Type
      generate_field(universal_fields[[9]]),  # Manuscript Revision
      generate_field(universal_fields[[11]]), # Specific Questions
      
      hr(),
      actionButton("submit_form", "Submit Consultation Request",
                   class = "btn btn-primary btn-lg btn-block",
                   icon = icon("paper-plane")),
      br(), br(),
      downloadButton("download_excel", "Download All Requests",
                     class = "btn btn-success btn-block",
                     icon = icon("download"))
    ),
    
    mainPanel(
      width = 8,
      class = "results-panel",
      h4(icon("table"), " Recent Consultation Requests"),
      tableOutput("submissions_table"),
      br(),
      textOutput("submission_count")
    )
  ),
  
  br(), br()
)

# ==================== SERVER ====================
server <- function(input, output, session) {
  
  sjUser <- session$user
  #sjUser <- "ddarnell"
  
  # sjUser <- session$user
  # userGet <- GET(paste("http://splpgsf02.stjude.org:5000/api/users/", sjUser, sep=''))
  # userMeta <- content(userGet)
  
  userMeta <- list(
    firstname = "TestFirst",
    lastname = "TestLast",
    email = "test@example.com",
    department = "TestDepartment",
    piGroup = c("PI1", "PI2", "PI3")
  )
  
  
  observe({
    if ("hartwell" %in% input$selected_core && "cab" %notin% input$selected_core) {
      output$alertMessage <- renderText("We recommend adding consultation with CAB.")
    } else {
      output$alertMessage <- renderText(NULL)
    }
    
    updateTextInput(session, "requester_name", value = userMeta$firstname)
    updateTextInput(session, "requester_email", value = userMeta$email)
    updateTextInput(session, "department", value = userMeta$department)
    updateSelectInput(session, "pi_name", choices = userMeta$piGroup)
    updateDateInput(session, "project_date", value = input$consult_date + 14)
  })
  
  disable("requester_name")
  disable("requester_email")
  
  # Store all consultation requests
  consultation_requests <- reactiveVal(data.frame(
    Core = character(),
    Requester_Name = character(),
    Requester_Email = character(),
    PI_Name = character(),
    Department = character(),
    Project_Title = character(),
    Project_Description = character(),
    Preferred_Consult_Date = character(),
    Preferred_Project_Date = character(),
    Consultation_Type = character(),
    Specific_Questions = character(),
    Submission_Timestamp = character(),
    stringsAsFactors = FALSE
  ))
  
  # Validate and submit form
  observeEvent(input$submit_form, {
    
    # Validation - check required fields
    if (length(input$selected_core)==0 || input$requester_name == "" || 
        input$requester_email == "" || input$pi_name == "" ||
        input$department == "" || input$project_title == "" ||
        input$project_description == "" || input$consultation_type == "") {
      showModal(modalDialog(
        title = "Missing Required Fields",
        "Please fill in all required fields (*) before submitting.",
        easyClose = TRUE,
        footer = modalButton("OK")
      ))
      return()
    }
    
    # Get core name(s)
    core_vec <- input$selected_core
    core_display <- paste(core_vec, collapse = ", ")
    
    # Create new request
    new_request <- data.frame(
      Core = core_display,
      Requester_Name = input$requester_name,
      Requester_Email = input$requester_email,
      PI_Name = input$pi_name,
      Department = input$department,
      Project_Title = input$project_title,
      Project_Description = input$project_description,
      Preferred_Consult_Date = as.character(input$consult_date),
      Preferred_Project_Date = as.character(input$project_date),
      Consultation_Type = input$consultation_type,
      Specific_Questions = input$specific_questions,
      Submission_Timestamp = as.character(Sys.time()),
      stringsAsFactors = FALSE
    )
    
    # Add to existing requests
    current_requests <- consultation_requests()
    updated_requests <- rbind(current_requests, new_request)
    consultation_requests(updated_requests)
    
    subject <- "Consultation Request"
    
    body_html <- sprintf(
      paste0(
        "<p><strong>%s</strong> has requested a consultation with your Shared Resource(s).</p>",
        "<p><strong>Cores:</strong> %s</p>",
        "<p><strong>PI:</strong> %s<br>",
        "<strong>Department:</strong> %s<br>",
        "<strong>Project Title:</strong> %s</p>",
        "<p><strong>Description:</strong><br>%s</p>",
        "<p><strong>Preferred consult date:</strong> %s<br>",
        "<strong>Preferred project start:</strong> %s<br>",
        "<strong>Consultation type:</strong> %s</p>",
        "<p><strong>Specific questions:</strong><br>%s</p>",
        "<hr><p>Submitted: %s</p>"
      ),
      input$requester_name,
      core_display,
      input$pi_name,
      input$department,
      input$project_title,
      htmltools::htmlEscape(input$project_description),
      as.character(input$consult_date),
      as.character(input$project_date),
      input$consultation_type,
      htmltools::htmlEscape(ifelse(is.null(input$specific_questions) || input$specific_questions == "", "(none)", input$specific_questions)),
      format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    
    smtp <- emayili::server(
      host = "smtp.stjude.org",
      port  = 25
    )
    
    email <- emayili::envelope() |>
      emayili::from(sprintf("%s, %s <%s>", userMeta$lastname, userMeta$firstname, userMeta$email)) |>
      emayili::to(userMeta$email) |>
      emayili::cc("Daniel.Darnell@stjude.org") |>
      emayili::reply(userMeta$email) |>
      emayili::subject(subject) |>
      emayili::html(body_html)
    
    smtp(email)
    
    # Success message
    showModal(modalDialog(
      title = "Consultation Request Submitted!",
      paste0("Your consultation request for ", core_display, " has been submitted. ",
             "Shared Resource staff will contact you at ", input$requester_email, " to schedule your consultation."),
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
    
    # Clear form for next submission
    updateSelectInput(session, "selected_core", selected = character(0))
    updateTextInput(session, "requester_name", value = "")
    updateTextInput(session, "requester_email", value = "")
    updateSelectInput(session, "pi_name", selected = "")
    updateTextInput(session, "department", value = "")
    updateTextInput(session, "project_title", value = "")
    updateTextAreaInput(session, "project_description", value = "")
    updateDateInput(session, "consult_date", value = Sys.Date())
    updateSelectInput(session, "consultation_type", selected = "")
    updateTextAreaInput(session, "specific_questions", value = "")
  })
  
  # Display submissions table
  output$submissions_table <- renderTable({
    data <- consultation_requests()
    if (nrow(data) == 0) {
      return(data.frame(Message = "No consultation requests yet"))
    }
    
    # Show last 10 requests with key info
    recent_data <- tail(data, 10)
    recent_data[, c("Core", "Requester_Name", "PI_Name", "Preferred_Consult_Date", "Preferred_Project_Date", "Consultation_Type")]
  })
  
  # Display submission count
  output$submission_count <- renderText({
    paste("Total consultation requests:", nrow(consultation_requests()))
  })
  
  # Download Excel file
  output$download_excel <- downloadHandler(
    filename = function() {
      paste0("Consultation_Requests_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      write_xlsx(consultation_requests(), file)
    }
  )
}

# Run app
shinyApp(ui = ui, server = server)
