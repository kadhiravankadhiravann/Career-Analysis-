library(shiny)
library(ggplot2)
library(DBI)
library(openxlsx)
library(grDevices)
library(graphics)

`%||%` <- function(a, b) if (is.null(a)) b else a

register_server_core <- function(input, output, session) {
  state <- reactiveValues(
    page = "welcome",
    user_authenticated = FALSE,
    user_meta = list(username="", name="", gmail="", phone=""),
    last_computed_missing = NULL,
    last_computed_matched = NULL,
    last_computed_match_pct = NULL,
    last_job_role = NULL,
    login_error = NULL,
    signup_error = NULL,
    admin_authenticated = FALSE,
    admin_login_error = NULL,
    admin_edit_target = NULL
  )
  admin_users_version <- reactiveVal(0)
  bump_admin_users <- function() admin_users_version(admin_users_version() + 1)
  
  # ---- Reusable popup helpers (avoids duplicated modalDialog code) ----
  notify_success <- function(msg) {
    showModal(modalDialog(title = tagList(icon("check-circle"), " Success"), msg, easyClose = TRUE, footer = modalButton("OK")))
  }
  notify_error <- function(msg) {
    showModal(modalDialog(title = tagList(icon("exclamation-triangle"), " Error"), msg, easyClose = TRUE, footer = modalButton("Dismiss")))
  }
  
  # ---- Reusable validators ----
  is_valid_email <- function(x) grepl("^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$", x %||% "", perl = TRUE)
  is_valid_indian_mobile <- function(x) grepl("^[6-9][0-9]{9}$", gsub("[^0-9]", "", x %||% ""))
  
  portal_registry <- data.frame(
    Portal_ID = 1:20,
    Platform_Name = c("Naukri Hub", "LinkedIn Jobs", "Indeed Engine", "Glassdoor Matrix", "Foundit Global",
                      "Upwork Enterprise", "FlexJobs Remote", "Dice Tech Target", "ZipRecruiter Pro", "AngelList Talent",
                      "CareerBuilder Node", "Monster Network", "SimplyHired Array", "Snagajob Local", "Robert Half Tech",
                      "TechFetch Hub", "Hired Matching", "Guru Freelance", "Toptal Premium", "WeWorkRemote"),
    UrlPattern = c(
      "https://www.naukri.com/%s-jobs",
      "https://www.linkedin.com/jobs/search/?keywords=%s",
      "https://www.indeed.com/jobs?q=%s",
      "https://www.glassdoor.com/Job/jobs.htm?sc.keyword=%s",
      "https://www.foundit.in/search/%s-jobs",
      "https://www.upwork.com/nx/jobs/search/?q=%s",
      "https://www.flexjobs.com/search?searchkeyword=%s",
      "https://www.dice.com/jobs?q=%s",
      "https://www.ziprecruiter.com/candidate/search?search=%s",
      "https://wellfound.com/jobs?query=%s",
      "https://www.careerbuilder.com/jobs?keywords=%s",
      "https://www.monster.com/jobs/search?q=%s",
      "https://www.simplyhired.com/search?q=%s",
      "https://www.snagajob.com/search?q=%s",
      "https://www.roberthalf.com/us/en/jobs?keywords=%s",
      "https://www.techfetch.com/search?q=%s",
      "https://hired.com/",
      "https://www.guru.com/d/jobs/q/%s/",
      "https://www.toptal.com/",
      "https://weworkremotely.com/remote-jobs/search?term=%s"
    ),
    stringsAsFactors = FALSE
  )
  
  build_portal_url <- function(pattern, job_role) {
    query <- if (!is.null(job_role) && nzchar(job_role)) job_role else "jobs"
    if (grepl("%s", pattern)) sprintf(pattern, URLencode(gsub(" ", "-", tolower(query)), reserved = TRUE)) else pattern
  }
  
  build_report_message <- function() {
    paste0(
      "Hi Sir/Mam,\n\n",
      "CAREER SKILL-GAP ANALYSIS REPORT\n",
      "Name: ", state$user_meta$name, "\n",
      "Gmail: ", state$user_meta$gmail, "\n",
      "Phone: ", if (nzchar(state$user_meta$phone %||% "")) state$user_meta$phone else "Not provided", "\n",
      "Job Role: ", state$last_job_role %||% "N/A", "\n",
      "Match Percentage: ", state$last_computed_match_pct %||% 0, "%\n",
      "MATCHED SKILLS:\n", paste(sapply(state$last_computed_matched, function(s) paste("-", s)), collapse = "\n"), "\n",
      "MISSING SKILLS:\n", paste(sapply(state$last_computed_missing, function(s) paste("-", s)), collapse = "\n"), "\n\n",
      "Thanking you"
    )
  }
  build_report_lines <- function() strsplit(build_report_message(), "\n")[[1]]
  
  output$display_router <- renderUI({
    if (state$page == "welcome") return(welcome_ui())
    if (state$page == "auth") return(auth_ui())
    if (state$page == "app_workspace") return(main_app_ui(state$user_meta$name))
    if (state$page == "admin_login") return(admin_login_ui())
    if (state$page == "admin_panel") return(admin_panel_ui())
  })
  
  observeEvent(input$go_to_auth, { state$page <- "auth" })
  observeEvent(input$cancel_auth, { state$page <- "welcome" })
  observeEvent(input$cancel_auth_2, { state$page <- "welcome" })
  observeEvent(input$go_to_admin_login, { state$page <- "admin_login" })
  observeEvent(input$cancel_admin_auth, { state$page <- "welcome" })
  
  # ---- Home page card navigation ----
  observeEvent(input$home_card_career,   { updateNavbarPage(session, "main_tabs", selected = "career_tab") })
  observeEvent(input$home_card_skillgap, { updateNavbarPage(session, "main_tabs", selected = "career_tab") })
  observeEvent(input$home_card_learn,    { updateNavbarPage(session, "main_tabs", selected = "learn_tab") })
  observeEvent(input$home_card_apply,    { updateNavbarPage(session, "main_tabs", selected = "portal_tab") })
  
  observeEvent(input$logout_btn, {
    state$user_authenticated <- FALSE
    state$user_meta <- list(username="", name="", gmail="", phone="")
    state$last_computed_missing <- NULL
    state$last_computed_matched <- NULL
    state$last_computed_match_pct <- NULL
    state$last_job_role <- NULL
    state$admin_authenticated <- FALSE
    state$page <- "welcome"
  })
  
  # ---- Admin Login ----
  output$admin_login_error_msg <- renderUI({
    if (!is.null(state$admin_login_error)) div(class = "field-error", icon("exclamation-circle"), " ", state$admin_login_error)
  })
  
  observeEvent(input$submit_admin_login, {
    state$admin_login_error <- NULL
    if (trimws(input$admin_username %||% "") == "administrator" && (input$admin_password %||% "") == "admin@123") {
      state$admin_authenticated <- TRUE
      state$page <- "admin_panel"
    } else {
      state$admin_login_error <- "Invalid admin username or password."
    }
  })
  
  # ---- Sign Up ----
  output$signup_error_msg <- renderUI({
    if (!is.null(state$signup_error)) div(class = "field-error", icon("exclamation-circle"), " ", state$signup_error)
  })
  
  observeEvent(input$submit_signup, {
    state$signup_error <- NULL
    if (!nzchar(trimws(input$signup_user %||% "")) || !nzchar(trimws(input$signup_pass %||% "")) ||
        !nzchar(trimws(input$signup_name %||% "")) || !nzchar(trimws(input$signup_gmail %||% "")) ||
        !nzchar(trimws(input$signup_phone %||% ""))) {
      state$signup_error <- "Please fill all required (*) fields."
      return()
    }
    if (!is_valid_email(input$signup_gmail)) {
      state$signup_error <- "Please enter a valid Gmail/email address."
      return()
    }
    if (!is_valid_indian_mobile(input$signup_phone)) {
      state$signup_error <- "Please enter a valid 10-digit Indian mobile number (starting 6-9)."
      return()
    }
    if (username_exists(input$signup_user)) {
      state$signup_error <- "Username already taken."
      return()
    }
    add_user(input$signup_user, input$signup_pass, input$signup_name,
             input$signup_phone, input$signup_gmail)
    notify_success("Account registered! You can now log in.")
  })
  
  # ---- Login ----
  output$login_error_msg <- renderUI({
    if (!is.null(state$login_error)) div(class = "field-error", icon("exclamation-circle"), " ", state$login_error)
  })
  
  observeEvent(input$submit_login, {
    state$login_error <- NULL
    if (!nzchar(trimws(input$login_user %||% "")) || !nzchar(trimws(input$login_pass %||% ""))) {
      state$login_error <- "Please enter both username and password."
      return()
    }
    matched_user <- check_login(input$login_user, input$login_pass)
    if (nrow(matched_user) > 0) {
      state$user_meta$username <- matched_user$username[1]
      state$user_meta$name     <- matched_user$name[1]
      state$user_meta$gmail    <- matched_user$gmail[1]
      state$user_meta$phone    <- matched_user$phone[1]
      state$user_authenticated <- TRUE
      state$page <- "app_workspace"
    } else {
      state$login_error <- "Invalid username or password."
    }
  })
  
  output$course_ui_container <- renderUI({
    req(input$stream)
    con <- get_db_conn(); on.exit(dbDisconnect(con))
    courses <- dbGetQuery(con, "SELECT DISTINCT course FROM courses WHERE LOWER(stream) = LOWER(?)",
                          params = list(trimws(input$stream)))$course
    selectInput("course", "Select Course", choices = c("", courses))
  })
  
  output$job_ui_container <- renderUI({
    req(input$course)
    con <- get_db_conn(); on.exit(dbDisconnect(con))
    jobs <- dbGetQuery(con, "SELECT DISTINCT job_role FROM job_roles WHERE LOWER(course) = LOWER(?)",
                       params = list(trimws(input$course)))$job_role
    selectInput("job_role", "Select Job Role", choices = c("", jobs))
  })
  
  observe({
    req(input$job_role)
    con <- get_db_conn(); on.exit(dbDisconnect(con))
    req_skills <- dbGetQuery(con, "SELECT skill FROM skills WHERE LOWER(job_role) = LOWER(?)",
                             params = list(trimws(input$job_role)))$skill
    
    output$analysis_results_container <- renderUI({
      tags$div(class = "info-card",
               h5(icon("list-check"), " Required Skills Matrix:"),
               wellPanel(style="max-height:120px; overflow-y:auto;", tags$ul(lapply(req_skills, function(s) tags$li(s)))),
               selectizeInput("user_skills", "Select Your Skills", choices = req_skills, multiple = TRUE, options = list(plugins = list('remove_button'))),
               actionButton("calc_gap", tagList(icon("magnifying-glass-chart"), " Analyze Profile Gap"), class="btn-info", style="width:100%;")
      )
    })
  })
  
  observeEvent(input$calc_gap, {
    req(input$job_role)
    con <- get_db_conn(); on.exit(dbDisconnect(con))
    total_req <- unique(dbGetQuery(con, "SELECT skill FROM skills WHERE LOWER(job_role) = LOWER(?)",
                                   params = list(trimws(input$job_role)))$skill)
    user_has <- input$user_skills
    
    matched <- intersect(total_req, user_has)
    missing <- setdiff(total_req, user_has)
    pct <- if (length(total_req) > 0) round((length(matched) / length(total_req)) * 100, 2) else 0
    
    state$last_computed_missing <- missing
    state$last_computed_matched <- matched
    state$last_computed_match_pct <- pct
    state$last_job_role <- input$job_role
    
    output$analysis_results_container <- renderUI({
      tagList(
        div(class = "info-card", style="margin-bottom:15px;",
            h4(icon("chart-simple"), " Skill Match"),
            div(class = "match-progress-track",
                div(class = "match-progress-fill", style = paste0("width:", pct, "%;"), paste0(pct, "%"))
            ),
            br(),
            fluidRow(
              column(6,
                     p(icon("check", style="color:var(--success);"), strong(paste0(" Matched (", length(matched), "):"))),
                     if (length(matched) > 0) tagList(lapply(matched, function(s) span(class="skill-pill pill-matched", s))) else p("None yet", style="color:#95a5a6;")
              ),
              column(6,
                     p(icon("xmark", style="color:var(--danger);"), strong(paste0(" Missing (", length(missing), "):"))),
                     if (length(missing) > 0) tagList(lapply(missing, function(s) span(class="skill-pill pill-missing", s))) else p("None - full match!", style="color:#95a5a6;")
              )
            )
        ),
        div(class = "info-card", plotOutput("analysis_pie", height="220px"))
      )
    })
    
    output$analysis_pie <- renderPlot({
      df <- data.frame(Category = c("Matched", "Missing"), Total = c(length(matched), length(missing)))
      ggplot(df, aes(x="", y=Total, fill=Category)) +
        geom_bar(stat="identity", width=1) + coord_polar("y") +
        theme_void() + scale_fill_manual(values=c("Matched"="#27ae60", "Missing"="#e74c3c"))
    })
    
    notify_success("Analysis completed successfully.")
  })
  
  # ---- Learn ----
  output$learning_redirect_container <- renderUI({
    if (is.null(state$last_computed_missing) || length(state$last_computed_missing) == 0) {
      return(div(class="info-card", align="center", icon("circle-info", class="fa-2x", style="color:var(--secondary);"),
                 p("Run standard evaluation sequence inside Career Analysis tab to check for missing profiles.", style="margin-top:10px;")))
    }
    tagList(
      lapply(state$last_computed_missing, function(sk) {
        yt_url <- paste0("https://www.youtube.com/results?search_query=", URLencode(paste(sk, "tutorial"), reserved = TRUE))
        div(class = "skill-card",
            h5(icon("puzzle-piece"), " ", sk, style="font-weight:700;"),
            fluidRow(
              column(7,
                     tags$a(href = yt_url, target = "_ytSearchWindow",
                            div(class = "yt-card",
                                icon("youtube", class = "fa-3x", style="color:#ff0000; margin-bottom:8px;"),
                                p(paste("Search YouTube for", sk, "tutorials"), style="color:white; margin:0;")
                            )
                     )
              ),
              column(5,
                     p(icon("external-link-alt"), " Full courses (opens in a new tab):"),
                     tags$a(href=paste0("https://www.coursera.org/search?query=", URLencode(sk)), target="_coursesWindow", class="btn btn-sm btn-primary", style="margin-bottom:8px; width:100%;", "Coursera"),
                     br(),
                     tags$a(href=paste0("https://www.udemy.com/courses/search/?q=", URLencode(sk)), target="_coursesWindow", class="btn btn-sm btn-success", style="width:100%;", "Udemy")
              )
            )
        )
      })
    )
  })
  
  # ---- Apply / Match Portal ----
  output$match_portal_cards <- renderUI({
    job_role <- if (!is.null(input$job_role) && nzchar(input$job_role)) input$job_role else NULL
    cards <- lapply(seq_len(nrow(portal_registry)), function(i) {
      url <- build_portal_url(portal_registry$UrlPattern[i], job_role)
      column(3,
             tags$a(href = url, target = "_portalWindow", style = "text-decoration:none; color:inherit;",
                    div(class = "portal-card",
                        icon("building", style="color:var(--secondary); margin-bottom:6px;"),
                        h5(portal_registry$Platform_Name[i], style="font-weight:700; color:#2c3e50; margin-bottom:6px;"),
                        p(if (!is.null(job_role)) paste("Jobs for:", job_role) else "Browse all jobs",
                          style="font-size:12px; color:#7f8c8d; margin:0;")
                    )
             )
      )
    })
    tagList(fluidRow(cards[1:4]), fluidRow(cards[5:8]), fluidRow(cards[9:12]), fluidRow(cards[13:16]), fluidRow(cards[17:20]))
  })
  
  # ---- Download Reports ----
  output$send_details_summary <- renderUI({
    tagList(
      p(icon("envelope"), strong(" Gmail ID: "), state$user_meta$gmail),
      p(icon("phone"), strong(" Phone: "), if (nzchar(state$user_meta$phone %||% "")) state$user_meta$phone else "Not provided")
    )
  })
  
  observeEvent(input$download_triggered, {
    kind <- input$download_triggered$type
    label <- switch(kind, excel = "Excel report", pdf = "PDF report", image = "Image report", "File")
    notify_success(paste0(label, " downloaded successfully."))
  })
  
  # ---- Downloads ----
  output$download_excel <- downloadHandler(
    filename = function() "career_skill_analysis.xlsx",
    content = function(file) {
      df <- data.frame(
        Field = c("Name","Gmail","Phone","Job Role","Match %","Matched Skills","Missing Skills"),
        Value = c(state$user_meta$name, state$user_meta$gmail,
                  state$user_meta$phone %||% "N/A", state$last_job_role %||% "N/A",
                  paste0(state$last_computed_match_pct %||% 0, "%"),
                  paste(state$last_computed_matched, collapse = ", "),
                  paste(state$last_computed_missing, collapse = ", "))
      )
      write.xlsx(df, file, overwrite = TRUE)
    }
  )
  
  output$download_pdf <- downloadHandler(
    filename = function() "career_skill_analysis.pdf",
    content = function(file) {
      lines <- build_report_lines()
      pdf(file, width = 8.5, height = 11)
      plot.new()
      graphics::text(0.02, seq(0.95, by = -0.04, length.out = length(lines)), lines, adj = 0, cex = 0.9, family = "sans")
      dev.off()
    }
  )
  
  output$download_image <- downloadHandler(
    filename = function() "career_skill_analysis.png",
    content = function(file) {
      lines <- build_report_lines()
      png(file, width = 900, height = 700)
      plot.new()
      graphics::text(0.02, seq(0.95, by = -0.045, length.out = length(lines)), lines, adj = 0, cex = 1.1, family = "sans")
      dev.off()
    }
  )
  
  # =====================================================================================
  # ADMIN PANEL
  # =====================================================================================
  
  # ---- User Access table ----
  output$user_access_table <- renderUI({
    admin_users_version()  # establishes reactive dependency so the table refreshes after any change
    users <- read_users_df()
    if (nrow(users) == 0) return(p(style="color:#7f8c8d; margin-top:15px;", "No users yet."))
    
    tags$table(class = "table table-striped table-bordered", style = "margin-top:15px; background:white;",
               tags$thead(tags$tr(
                 tags$th("Username"), tags$th("Password"), tags$th("Name"), tags$th("Phone"), tags$th("Gmail"), tags$th("Action")
               )),
               tags$tbody(
                 lapply(seq_len(nrow(users)), function(i) {
                   u <- users[i, ]
                   tags$tr(
                     tags$td(u$username), tags$td(u$password), tags$td(u$name), tags$td(u$phone), tags$td(u$gmail),
                     tags$td(
                       tags$button(class = "btn btn-xs btn-warning", style = "margin-right:5px;",
                                   onclick = sprintf("Shiny.setInputValue('admin_edit_user', '%s', {priority:'event'})", u$username),
                                   icon("pen"), " Update"),
                       tags$button(class = "btn btn-xs btn-danger",
                                   onclick = sprintf("Shiny.setInputValue('admin_delete_user', '%s', {priority:'event'})", u$username),
                                   icon("trash"), " Delete")
                     )
                   )
                 })
               )
    )
  })
  
  observeEvent(input$admin_delete_user, {
    tryCatch({
      delete_user(input$admin_delete_user)
      bump_admin_users()
      notify_success(paste0("User '", input$admin_delete_user, "' deleted."))
    }, error = function(e) notify_error(paste("Delete failed:", e$message)))
  })
  
  observeEvent(input$admin_edit_user, {
    users <- read_users_df()
    row <- users[users$username == input$admin_edit_user, ]
    if (nrow(row) == 0) return()
    state$admin_edit_target <- input$admin_edit_user
    showModal(modalDialog(
      title = "Update User",
      textInput("edit_username", "Username", value = row$username[1]),
      passwordInput("edit_password", "Password", value = row$password[1]),
      textInput("edit_name", "First Name", value = row$name[1]),
      textInput("edit_phone", "Phone Number", value = row$phone[1]),
      textInput("edit_gmail", "Gmail", value = row$gmail[1]),
      footer = tagList(modalButton("Cancel"), actionButton("save_edit_user", "Save", class = "btn-success"))
    ))
  })
  
  observeEvent(input$save_edit_user, {
    tryCatch({
      if (!nzchar(trimws(input$edit_username %||% "")) || !nzchar(trimws(input$edit_password %||% "")) ||
          !nzchar(trimws(input$edit_name %||% "")) || !nzchar(trimws(input$edit_phone %||% "")) ||
          !nzchar(trimws(input$edit_gmail %||% ""))) {
        notify_error("All fields are required.")
        return()
      }
      if (!is_valid_email(input$edit_gmail)) { notify_error("Please enter a valid Gmail address."); return() }
      if (!is_valid_indian_mobile(input$edit_phone)) { notify_error("Please enter a valid 10-digit Indian mobile number."); return() }
      update_user(state$admin_edit_target, trimws(input$edit_username), input$edit_password,
                  trimws(input$edit_name), trimws(input$edit_phone), trimws(input$edit_gmail))
      removeModal()
      bump_admin_users()
      notify_success("User updated successfully.")
    }, error = function(e) notify_error(paste("Update failed:", e$message)))
  })
  
  observeEvent(input$open_add_user, {
    showModal(modalDialog(
      title = "Add User",
      textInput("new_username", "Create Username"),
      passwordInput("new_password", "Create Password"),
      textInput("new_name", "Create First Name"),
      textInput("new_phone", "Create Phone Number"),
      textInput("new_gmail", "Create Gmail"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_add_user", "Add", class = "btn-success"))
    ))
  })
  
  observeEvent(input$confirm_add_user, {
    if (!nzchar(trimws(input$new_username %||% "")) || !nzchar(trimws(input$new_password %||% "")) ||
        !nzchar(trimws(input$new_name %||% "")) || !nzchar(trimws(input$new_phone %||% "")) ||
        !nzchar(trimws(input$new_gmail %||% ""))) {
      notify_error("All fields are required.")
      return()
    }
    if (username_exists(trimws(input$new_username))) { notify_error("That username is already taken."); return() }
    if (!is_valid_email(input$new_gmail)) { notify_error("Please enter a valid Gmail address."); return() }
    if (!is_valid_indian_mobile(input$new_phone)) { notify_error("Please enter a valid 10-digit Indian mobile number."); return() }
    tryCatch({
      add_user(trimws(input$new_username), input$new_password, trimws(input$new_name),
               trimws(input$new_phone), trimws(input$new_gmail))
      removeModal()
      bump_admin_users()
      notify_success("User added successfully.")
    }, error = function(e) notify_error(paste("Add failed:", e$message)))
  })
  
  # ---- Add Stream / Course / Job Role / Skill ----
  observeEvent(input$open_add_stream, {
    showModal(modalDialog(
      title = "Add Stream",
      textInput("new_stream_name", "Stream Name"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_add_stream", "Add", class = "btn-success"))
    ))
  })
  observeEvent(input$confirm_add_stream, {
    if (!nzchar(trimws(input$new_stream_name %||% ""))) { notify_error("Stream name is required."); return() }
    tryCatch({
      add_stream(input$new_stream_name)
      removeModal()
      notify_success("Stream added successfully.")
    }, error = function(e) notify_error(paste("Add failed:", e$message)))
  })
  
  observeEvent(input$open_add_course, {
    showModal(modalDialog(
      title = "Add Course",
      selectInput("new_course_stream", "Stream", choices = get_all_streams()),
      textInput("new_course_name", "Course Name"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_add_course", "Add", class = "btn-success"))
    ))
  })
  observeEvent(input$confirm_add_course, {
    if (!nzchar(trimws(input$new_course_name %||% ""))) { notify_error("Course name is required."); return() }
    tryCatch({
      add_course(input$new_course_stream, input$new_course_name)
      removeModal()
      notify_success("Course added successfully.")
    }, error = function(e) notify_error(paste("Add failed:", e$message)))
  })
  
  observeEvent(input$open_add_jobrole, {
    showModal(modalDialog(
      title = "Add Job Role",
      selectInput("new_jobrole_course", "Course", choices = get_all_courses()),
      textInput("new_jobrole_name", "Job Role Name"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_add_jobrole", "Add", class = "btn-success"))
    ))
  })
  observeEvent(input$confirm_add_jobrole, {
    if (!nzchar(trimws(input$new_jobrole_name %||% ""))) { notify_error("Job role name is required."); return() }
    tryCatch({
      add_job_role(input$new_jobrole_course, input$new_jobrole_name)
      removeModal()
      notify_success("Job role added successfully.")
    }, error = function(e) notify_error(paste("Add failed:", e$message)))
  })
  
  observeEvent(input$open_add_skill, {
    showModal(modalDialog(
      title = "Add Skill",
      selectInput("new_skill_jobrole", "Job Role", choices = get_all_job_roles()),
      textInput("new_skill_name", "Skill Name"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_add_skill", "Add", class = "btn-success"))
    ))
  })
  observeEvent(input$confirm_add_skill, {
    if (!nzchar(trimws(input$new_skill_name %||% ""))) { notify_error("Skill name is required."); return() }
    tryCatch({
      add_skill(input$new_skill_jobrole, input$new_skill_name)
      removeModal()
      notify_success("Skill added successfully.")
    }, error = function(e) notify_error(paste("Add failed:", e$message)))
  })
}