library(shiny)
library(bslib)
library(DT)

app_head <- tags$head(
  tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/animate.css/4.1.1/animate.min.css"),
  tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Poppins:wght@400;600;700;800&display=swap"),
  tags$style(HTML("
    body, .navbar, .btn, h1, h2, h3, h4, h5 { font-family: 'Poppins', sans-serif; }
    :root {
      --primary: #1abc9c; --primary-dark: #149174; --secondary: #3498db;
      --navy: #22313f; --bg-soft: #f4f7f9; --danger: #e74c3c; --danger-dark: #b93425; --success: #27ae60;
    }
    body { background: var(--bg-soft); }
    .navbar { background-color: var(--navy) !important; box-shadow: 0 2px 8px rgba(0,0,0,0.15); }
    .navbar .container-fluid { display: grid !important; grid-template-columns: 1fr auto 1fr; align-items: center; }
    .navbar .navbar-header, .navbar-brand { grid-column: 1; justify-self: start; }
    .navbar-collapse { grid-column: 2; justify-self: center; }
    .navbar-nav { display: flex !important; float: none !important; margin: 0 !important; }
    .navbar .navbar-nav .nav-link, .navbar-brand { color: #ecf0f1 !important; font-weight: 600; }
    .navbar .navbar-nav .nav-link.active { color: var(--primary) !important; border-bottom: 2px solid var(--primary); }
    .global-logout-btn { position: fixed; top: 14px; right: 20px; z-index: 99999;
      background: var(--danger) !important; border-color: var(--danger) !important; color: white !important;
      font-weight: 600; box-shadow: 0 2px 8px rgba(0,0,0,0.25); }
    .global-logout-btn:hover { background: var(--danger-dark) !important; border-color: var(--danger-dark) !important; }
    .hero-banner { background: linear-gradient(135deg, var(--primary), var(--secondary)); color: white; padding: 36px; border-radius: 14px; margin-bottom: 25px; text-align: center; box-shadow: 0 10px 25px rgba(26,188,156,0.25); }
    .info-card { background: white; border-radius: 12px; padding: 22px; box-shadow: 0 4px 14px rgba(0,0,0,0.06); border-top: 4px solid var(--primary); height: 100%; }
    .clickable-card { display: block; text-decoration: none !important; color: inherit !important; cursor: pointer; transition: 0.2s ease; }
    .clickable-card:hover .info-card { transform: translateY(-5px); box-shadow: 0 10px 22px rgba(0,0,0,0.14); }
    .clickable-card:hover, .clickable-card:focus { text-decoration: none !important; color: inherit !important; }
    .portal-card { background: white; border-radius: 12px; padding: 16px; text-align: center; box-shadow: 0 3px 10px rgba(0,0,0,0.06); transition: 0.2s ease; height: 130px; display: flex; flex-direction: column; justify-content: center; border-top: 3px solid var(--secondary); }
    .portal-card:hover { transform: translateY(-5px); box-shadow: 0 10px 22px rgba(0,0,0,0.14); border-top-color: var(--primary); }
    .skill-card { background: white; border-radius: 12px; padding: 18px; box-shadow: 0 3px 10px rgba(0,0,0,0.06); margin-bottom: 18px; border-left: 4px solid var(--danger); }
    .yt-card { background: #22313f; border-radius: 8px; padding: 30px 15px; text-align:center; height:190px; display:flex; flex-direction:column; justify-content:center; align-items:center; }
    .yt-card:hover { background:#1a252f; }
    .brand-btn-primary { background: var(--primary) !important; border-color: var(--primary) !important; }
    .brand-btn-primary:hover { background: var(--primary-dark) !important; }
    .auth-card { background: white; border-radius: 16px; box-shadow: 0 15px 35px rgba(0,0,0,0.08); padding: 40px; }
    .match-progress-track { background:#e9ecef; border-radius: 20px; height: 26px; overflow:hidden; }
    .match-progress-fill { background: linear-gradient(90deg, var(--primary), var(--secondary)); height:100%; display:flex; align-items:center; justify-content:center; color:white; font-weight:700; transition: width 0.6s ease; }
    .field-error { color: var(--danger); font-size: 13px; margin-top: -8px; margin-bottom: 8px; }
    .skill-pill { display:inline-block; padding:5px 12px; border-radius:20px; font-size:13px; margin:3px; }
    .pill-matched { background:#d4f7e8; color:#137a52; }
    .pill-missing { background:#fbe0dd; color:#c0392b; }
    .tip-list li { margin-bottom: 8px; }
    @media (max-width: 768px) {
      .navbar .container-fluid { grid-template-columns: 1fr; justify-items: center; }
      .global-logout-btn { top: 8px; right: 8px; padding: 4px 10px; font-size: 12px; }
    }
  ")),
  tags$script(HTML("
    Shiny.addCustomMessageHandler('open_new_tab', function(url) {
      window.open(url, '_blank');
    });
    function notifyDownload(kind) {
      /* Wait a moment before showing the success popup, so it appears AFTER
         the browser actually saves the file, not the instant you click. */
      setTimeout(function() {
        Shiny.setInputValue('download_triggered', {type: kind, ts: Date.now()}, {priority: 'event'});
      }, 1200);
    }
  "))
)

welcome_ui <- function() {
  tagList(
    app_head,
    fluidRow(
      column(12, align = "center", style = "margin-top: 100px;",
             tags$div(class = "animate__animated animate__fadeInDown",
                      div(icon("compass", class = "fa-3x"), style = "color: var(--primary); margin-bottom: 15px;"),
                      h1("Welcome to Career Analysis", style = "font-size: 52px; font-weight: 800; color: #2c3e50;"),
                      p("Map Academic Paths to Live Industry Competencies Instantly", style = "font-size: 19px; color: #7f8c8d; margin-bottom: 35px;")
             ),
             actionButton("go_to_auth", tagList(icon("arrow-right"), " Get Started"), class = "btn-lg brand-btn-primary",
                          style = "color:white; padding: 15px 45px; font-size: 20px; border-radius: 50px; border:none;"),
             div(style="margin-top:18px;",
                 actionLink("go_to_admin_login", tagList(icon("user-shield"), " Admin Login"), style="color:#7f8c8d; font-size:13px;")
             ),
             fluidRow(style = "margin-top: 70px; max-width: 800px; margin-left:auto; margin-right:auto;",
                      column(4, div(class="info-card", icon("graduation-cap", class="fa-2x", style="color:var(--primary);"), h5("177+ Courses", style="margin-top:10px;"))),
                      column(4, div(class="info-card", icon("briefcase", class="fa-2x", style="color:var(--secondary);"), h5("6500+ Job Roles", style="margin-top:10px;"))),
                      column(4, div(class="info-card", icon("bullseye", class="fa-2x", style="color:var(--danger);"), h5("Skill Gap Analysis", style="margin-top:10px;")))
             )
      )
    )
  )
}

auth_ui <- function() {
  tagList(
    app_head,
    fluidRow(
      column(4, offset = 4, class = "auth-card", style = "margin-top: 50px;",
             div(align="center", icon("user-circle", class="fa-2x", style="color:var(--primary); margin-bottom:10px;")),
             tabsetPanel(id = "auth_tabs",
                         tabPanel("Login", style = "padding-top: 25px;",
                                  textInput("login_user", label = tagList(icon("user"), " Username")),
                                  passwordInput("login_pass", label = tagList(icon("lock"), " Password")),
                                  uiOutput("login_error_msg"),
                                  br(),
                                  div(style="display: flex; gap: 10px;",
                                      actionButton("submit_login", tagList(icon("sign-in-alt"), " Login"), class = "btn-success", style="flex: 1;"),
                                      actionButton("cancel_auth", "Cancel", class = "btn-secondary", style="flex: 1;")
                                  )
                         ),
                         tabPanel("Sign Up", style = "padding-top: 25px;",
                                  textInput("signup_user", label = tagList(icon("user"), " Username*")),
                                  passwordInput("signup_pass", label = tagList(icon("lock"), " Password*")),
                                  textInput("signup_name", label = tagList(icon("id-card"), " Name*")),
                                  div(style="display:flex; gap:8px;",
                                      div(style="flex:0 0 70px;", tags$label("Code"), tags$input(type="text", value="+91", disabled="disabled", class="form-control", style="text-align:center;")),
                                      div(style="flex:1;", textInput("signup_phone", label = tagList(icon("phone"), " Phone Number (10 digits)*")))
                                  ),
                                  textInput("signup_gmail", label = tagList(icon("envelope"), " Gmail ID*")),
                                  uiOutput("signup_error_msg"),
                                  br(),
                                  div(style="display: flex; justify-content: space-between;",
                                      actionButton("cancel_auth_2", "Cancel", class = "btn-secondary"),
                                      actionButton("submit_signup", tagList(icon("check"), " Save"), class = "btn-primary")
                                  )
                         )
             )
      )
    )
  )
}

admin_login_ui <- function() {
  tagList(
    app_head,
    fluidRow(
      column(4, offset = 4, class = "auth-card", style = "margin-top: 50px;",
             div(align="center",
                 icon("user-shield", class="fa-2x", style="color:var(--danger); margin-bottom:10px;"),
                 h3("Admin Login")
             ),
             textInput("admin_username", label = tagList(icon("user"), " Username")),
             passwordInput("admin_password", label = tagList(icon("lock"), " Password")),
             uiOutput("admin_login_error_msg"),
             br(),
             div(style="display: flex; gap: 10px;",
                 actionButton("submit_admin_login", tagList(icon("sign-in-alt"), " Login"), class = "btn-danger", style="flex: 1;"),
                 actionButton("cancel_admin_auth", "Cancel", class = "btn-secondary", style="flex: 1;")
             ),
             hr(),
             p(style="color:#95a5a6; font-size:12px; text-align:center;",
               "Forgot your username or password? Contact ", tags$b("sysadmin@jit.ac.in"), " for help.")
      )
    )
  )
}

admin_panel_ui <- function() {
  tagList(
    actionButton("logout_btn", tagList(icon("right-from-bracket"), " Logout"), class = "btn-sm global-logout-btn"),
    div(style="background-color:var(--navy); padding:18px 0; margin-bottom:0;",
        div(align="center",
            h2("Admin Panel", style="color:white; font-weight:800; margin:0;"),
            p("Manage users, streams, courses, job roles and skills", style="color:#bdc3c7; margin:6px 0 0 0;")
        )
    ),
    div(style="max-width:1100px; margin:30px auto; padding:0 20px;",
        
        h4(icon("layer-group"), " Manage Taxonomy"),
        p("Add new streams, courses, job roles, or skills used throughout the app.", style="color:#7f8c8d;"),
        fluidRow(
          column(3, actionButton("open_add_stream", tagList(icon("plus"), " Add Stream"), class="btn-primary", style="width:100%;")),
          column(3, actionButton("open_add_course", tagList(icon("plus"), " Add Course"), class="btn-primary", style="width:100%;")),
          column(3, actionButton("open_add_jobrole", tagList(icon("plus"), " Add Job Role"), class="btn-primary", style="width:100%;")),
          column(3, actionButton("open_add_skill", tagList(icon("plus"), " Add Skill"), class="btn-primary", style="width:100%;"))
        ),
        
        hr(style="margin:30px 0;"),
        
        div(style="display:flex; justify-content:space-between; align-items:center;",
            h4(icon("users"), " User Access"),
            actionButton("open_add_user", tagList(icon("user-plus"), " Add User"), class="btn-success")
        ),
        uiOutput("user_access_table")
    )
  )
}

main_app_ui <- function(user_name) {
  tagList(
    actionButton("logout_btn", tagList(icon("right-from-bracket"), " Logout"), class = "btn-sm global-logout-btn"),
    navbarPage(
      title = div(style="font-weight:700; color:white;", icon("briefcase"), " Career Analysis"),
      id = "main_tabs",
      header = app_head,
      collapsible = TRUE,
      
      tabPanel(tagList(icon("home"), " Home"), value = "home_tab",
               div(class = "hero-banner animate__animated animate__pulse animate__infinite animate__slower",
                   icon("chart-line", class = "fa-2x", style="margin-bottom:10px;"),
                   h2(paste0("Welcome", if (nzchar(user_name)) paste0(", ", user_name) else "", "!"), style="font-weight:700; margin:0;"),
                   p("Your personalized career and skills navigator.", style="margin:5px 0 0 0; opacity:0.9;")
               ),
               fluidRow(
                 column(3, actionLink("home_card_career", class = "clickable-card",
                                      div(class="info-card", icon("route", style="color:var(--primary);"), h5("1. Career Analysis"), p("Pick your stream, course & job role.", style="color:#7f8c8d;")))),
                 column(3, actionLink("home_card_skillgap", class = "clickable-card",
                                      div(class="info-card", icon("chart-pie", style="color:var(--secondary);"), h5("2. Skill Gap"), p("See your match % instantly.", style="color:#7f8c8d;")))),
                 column(3, actionLink("home_card_learn", class = "clickable-card",
                                      div(class="info-card", icon("graduation-cap", style="color:var(--danger);"), h5("3. Learn"), p("Close gaps with curated resources.", style="color:#7f8c8d;")))),
                 column(3, actionLink("home_card_apply", class = "clickable-card",
                                      div(class="info-card", icon("paper-plane", style="color:var(--primary-dark);"), h5("4. Apply"), p("Match with 20+ live job portals.", style="color:#7f8c8d;"))))
               ),
               br(),
               div(class = "info-card",
                   h4(icon("lightbulb"), " Quick Tips"),
                   tags$ul(class = "tip-list",
                           tags$li("Pick your exact stream (ITI/Diploma/UG/PG) first — job roles are filtered by course."),
                           tags$li("Select every skill you genuinely have — accuracy here drives your match %."),
                           tags$li("Missing under 30%? Focus on 2-3 high-impact skills before job hunting."),
                           tags$li("Use Apply after picking a job role — links become role-specific searches."),
                           tags$li("Download your analysis anytime from Download Reports.")
                   )
               )
      ),
      
      tabPanel(tagList(icon("route"), " Career Analysis"), value = "career_tab",
               p(class = "field-error", style = "color:#7f8c8d;", icon("circle-info"), " This section covers both course/job selection and your skill-gap results below."),
               sidebarLayout(
                 sidebarPanel(width = 4,
                              h4(icon("sliders-h"), " Track Configurator"),
                              selectInput("stream", "Select Stream", choices = c("", get_all_streams())),
                              uiOutput("course_ui_container"),
                              uiOutput("job_ui_container")
                 ),
                 mainPanel(width = 8,
                           uiOutput("analysis_results_container")
                 )
               )
      ),
      
      tabPanel(tagList(icon("th-large"), " Apply"), value = "portal_tab",
               h3(icon("bullseye"), " Live Job Placement Engines"),
               p("Click any portal card below — it opens a live job search for your selected role (reuses one tab, so it won't clutter your browser).", style="color:#7f8c8d;"),
               hr(),
               uiOutput("match_portal_cards")
      ),
      
      tabPanel(tagList(icon("graduation-cap"), " Learn"), value = "learn_tab",
               h3(icon("book-open"), " Missing Competency Resources"),
               p("Your learning dashboard adapts automatically depending on computed skill shortages.", style="color:#7f8c8d;"),
               hr(),
               uiOutput("learning_redirect_container")
      ),
      
      tabPanel(tagList(icon("download"), " Download Reports"), value = "send_tab",
               column(6, offset = 3, class = "auth-card", style="margin-top:40px;",
                      div(align="center",
                          icon("download", class="fa-2x", style="color:var(--primary); margin-bottom:10px;"),
                          h3("Download Your Analysis"),
                          p("Download your latest skill-gap analysis in the format you need.", style="color:#7f8c8d;")
                      ),
                      hr(),
                      uiOutput("send_details_summary"),
                      br(),
                      h5(icon("download"), " Download"),
                      fluidRow(
                        column(4, downloadButton("download_excel", "Excel", class="btn-sm", style="width:100%;", onclick="notifyDownload('excel')")),
                        column(4, downloadButton("download_pdf", "PDF", class="btn-sm", style="width:100%;", onclick="notifyDownload('pdf')")),
                        column(4, downloadButton("download_image", "Image", class="btn-sm", style="width:100%;", onclick="notifyDownload('image')"))
                      )
               )
      )
    )
  )
}