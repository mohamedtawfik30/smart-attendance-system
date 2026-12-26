library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(DT)
library(scales)
library(shinyjs)
library(lubridate) # ضرورية جداً للتحكم في بلوكات الوقت

# --- قراءة ملف الطلاب الأساسي مرة واحدة خارج السيرفر للسرعة ---
all_students_path <- "StudentPicsDataset (1).csv"
if (file.exists(all_students_path)) {
  all_students_df <- read.csv(all_students_path, encoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
} else {
  all_students_df <- data.frame() 
}

# 1. واجهة المستخدم (UI)
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Smart Attendance"),
  dashboardSidebar(
    uiOutput("sidebar_menu_content") 
  ),
  dashboardBody(
    useShinyjs(),
    tags$head(tags$style(HTML("
      .sidebar-collapse .main-sidebar { display: none !important; }
      .login-box { width: 400px; margin: 80px auto; }
      .dr-display { padding: 15px; color: #00ffa2; font-weight: bold; background: #222d32; text-align: center; }
      .central-container {
        display: flex;
        flex-direction: column;
        align-items: center;
        justify-content: center;
        height: 50vh;
        text-align: center;
      }
      .btn-session {
        font-size: 22px;
        padding: 15px 40px;
        font-weight: bold;
        border-radius: 10px;
        margin-top: 20px;
      }
      .completed-badge {
        background-color: #28a745;
        color: white;
        padding: 5px 15px;
        border-radius: 20px;
        font-size: 14px;
        margin-bottom: 10px;
        display: inline-block;
      }
    "))),
    uiOutput("page_content") 
  )
)

# 2. السيرفر (Server)
server <- function(input, output, session) {
  
  user_auth_status <- reactiveValues(is_logged_in = FALSE, lecturer_name = "")
  
  session_tracker <- reactiveValues(
    is_recording_active = FALSE, 
    is_showing_analysis = FALSE,
    archived_weeks = c() 
  )
  
  # --- دالة جلب البيانات مع توحيد حالة الحروف ومعالجة الوقت ---
  fetch_live_data <- reactive({
    req(input$selected_week, input$selected_course)
    if(input$selected_week == "None") return(NULL)
    input$end_session_btn
    attendance_path <- paste0(input$selected_course, ".csv")
    if (!file.exists(attendance_path)) return(NULL)
    raw_data <- read.csv(attendance_path, encoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
    if (nrow(raw_data) == 0) return(NULL)
    
    filtered_data <- raw_data %>% 
      filter(trimws(as.character(Week)) == trimws(input$selected_week)) %>%
      mutate(
        Mood = tolower(trimws(as.character(Mood))),
        # تحويل عمود الوقت لتنسيق POSIXct
        Time_Clean = as.POSIXct(Time, format="%H:%M:%S")
      )
    
    return(filtered_data)
  })
  
  observe({
    if (!user_auth_status$is_logged_in) {
      addClass(selector = "body", class = "sidebar-collapse")
    } else {
      removeClass(selector = "body", class = "sidebar-collapse")
    }
  })
  
  observeEvent(input$login_button, {
    if (input$user_input != "" && input$password_input == "1234") {
      user_auth_status$is_logged_in <- TRUE
      user_auth_status$lecturer_name <- input$user_input
    }
  })
  
  observeEvent(input$logout_action, { 
    user_auth_status$is_logged_in <- FALSE 
    session_tracker$is_recording_active = FALSE
    system("taskkill /im python.exe /f") 
  })
  
  output$sidebar_menu_content <- renderUI({
    req(user_auth_status$is_logged_in)
    sidebarMenu(
      div(class = "dr-display", icon("user-circle"), paste(" Dr.", user_auth_status$lecturer_name)),
      hr(),
      menuItem("Main Dashboard", tabName = "dashboard_view", icon = icon("dashboard")),
      br(),
      selectInput("selected_course", "Choose Course:", choices = c("Advanced Statistics", "Linear Algebra", "Operating System")),
      selectInput("selected_week", "Choose Week:", choices = c("None", paste("Week", 1:12))),
      hr(),
      actionButton("logout_action", "Logout", icon = icon("sign-out-alt"), class = "btn-danger", width = "80%", style="margin-left:10%")
    )
  })
  
  observeEvent(input$start_session_btn, {
    session_tracker$is_recording_active = TRUE
    session_tracker$is_showing_analysis = FALSE
    python_script <- "test_ai.py"
    system2("python", args = c(shQuote(python_script), shQuote(input$selected_week), shQuote(input$selected_course)), wait = FALSE) 
    showNotification(paste("AI Camera Enabled for", input$selected_course), type = "message")
  })
  
  observeEvent(input$end_session_btn, {
    session_tracker$is_recording_active = FALSE
    session_tracker$is_showing_analysis = TRUE
    system("taskkill /im python.exe /f")
    if (!(input$selected_week %in% session_tracker$archived_weeks)) {
      session_tracker$archived_weeks <- c(session_tracker$archived_weeks, input$selected_week)
    }
    showNotification("Session Closed.", type = "warning")
  })
  
  observeEvent(input$selected_week, {
    if (input$selected_week %in% session_tracker$archived_weeks) {
      session_tracker$is_recording_active = FALSE
      session_tracker$is_showing_analysis = TRUE
    } else {
      session_tracker$is_recording_active = FALSE
      session_tracker$is_showing_analysis = FALSE
    }
  })
  
  output$page_content <- renderUI({
    if (!user_auth_status$is_logged_in) {
      div(class = "login-box",
          div(style = "text-align: center; margin-bottom: 20px;", img(src = "logo.png", height = "120px", error = "LOGO")), 
          box(title = "Lecturer Portal", status = "primary", solidHeader = TRUE, width = NULL,
              textInput("user_input", "Username:"), passwordInput("password_input", "Password:"),
              actionButton("login_button", "Login", class = "btn-primary", width = "100%"))
      )
    } else {
      week_choice <- input$selected_week
      if (is.null(week_choice) || week_choice == "None") {
        div(class = "central-container", h2("Please select a week from the sidebar to initialize."))
      } else if (week_choice %in% session_tracker$archived_weeks || session_tracker$is_showing_analysis) {
        tagList(
          if(week_choice %in% session_tracker$archived_weeks) {
            div(style="text-align:center; margin-top:20px;", 
                span(class="completed-badge", icon("check"), "Attendance Record Archived"))
          } else { NULL },
          
          h2(paste("Session Analysis:", input$selected_course, "-", week_choice), style="text-align:center;"),
          
          fluidRow(
            valueBoxOutput("present_count_box", width = 4),
            valueBoxOutput("engagement_score_box", width = 4),
            valueBoxOutput("mood_summary_box", width = 4)
          ),
          
          # --- الميزة رقم 1: مخطط التفاعل الزمني (بلوكات كل ساعة) ---
          fluidRow(
            box(title = "Engagement Trend by Hour", status = "primary", width = 12, solidHeader = TRUE,
                plotOutput("engagement_timeline_plot", height = "280px"))
          ),
          
          # --- ميزة الـ Top 5 Engaged Students ---
          fluidRow(
            box(title = "Top 5 Engaged Students (Honor Roll)", status = "success", width = 12, solidHeader = TRUE,
                DTOutput("top_engaged_students_table"))
          ),
          
          fluidRow(
            box(title = "Mood Statistics", status = "warning", width = 6, solidHeader = TRUE, plotOutput("mood_chart")),
            box(title = "Data Table", status = "primary", width = 6, solidHeader = TRUE, DTOutput("attendance_table"))
          ),
          
          fluidRow(
            box(title = "Individual Student Analysis", status = "info", width = 12, solidHeader = TRUE,
                column(4, uiOutput("student_selector_ui")),
                column(8, plotOutput("student_pie_chart"))
            )
          ),
          
          fluidRow(
            box(title = "Absence List (الغائبون)", status = "danger", width = 12, solidHeader = TRUE, DTOutput("absent_table"))
          )
        )
      } else if (session_tracker$is_recording_active) {
        div(class = "central-container", h2("AI Recording in Progress...", style="color:#e67e22;"), p(paste("Course:", input$selected_course)), p(paste("Week:", week_choice)), actionButton("end_session_btn", "End Session", class = "btn-danger btn-session", icon = icon("stop")))
      } else {
        div(class = "central-container", h3(paste("System Ready for", input$selected_course)), actionButton("start_session_btn", "Start Session", class = "btn-success btn-session", icon = icon("play")))
      }
    }
  })
  
  # --- التعديل: التفاعل الزمني مقسم "بالساعة" ---
  output$engagement_timeline_plot <- renderPlot({
    df <- fetch_live_data()
    req(df, nrow(df) > 0)
    
    time_analysis <- df %>%
      mutate(score = case_when(
        Mood %in% c("happy", "surprise") ~ 100, 
        Mood == "neutral" ~ 75, 
        Mood %in% c("sad", "angry", "fear", "disgust") ~ 40, 
        TRUE ~ 60
      )) %>%
      # التعديل هنا: تجميع البيانات كل ساعة كاملة (1 hour)
      mutate(Time_Block = round_date(Time_Clean, "1 hour")) %>% 
      group_by(Time_Block) %>%
      summarise(avg_eng = mean(score))
    
    ggplot(time_analysis, aes(x = Time_Block, y = avg_eng)) +
      # عرض الأعمدة عريضة لتمثيل الساعة كاملة
      geom_col(fill = "#3c8dbc", alpha = 0.7, width = 3500) + 
      # خط درج يربط بين الساعات
      geom_step(color = "#2c3e50", size = 1.2, direction = "mid") +
      # تظليل منطقة التميز
      annotate("rect", xmin = min(time_analysis$Time_Block), xmax = max(time_analysis$Time_Block), 
               ymin = 80, ymax = 100, alpha = .1, fill = "green") +
      scale_x_datetime(labels = date_format("%I:%M %p"), breaks = "1 hour") +
      theme_minimal() +
      labs(x = "Lecture Hours", y = "Average Engagement (%)") +
      ylim(0, 100) +
      theme(
        axis.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()
      )
  })
  
  # --- ميزة الـ Top 5 Engaged Students ---
  output$top_engaged_students_table <- renderDT({
    df <- fetch_live_data()
    req(df, nrow(df) > 0)
    
    top_5 <- df %>%
      mutate(score = case_when(Mood %in% c("happy", "surprise") ~ 100, Mood == "neutral" ~ 75, Mood %in% c("sad", "angry", "fear", "disgust") ~ 40, TRUE ~ 60)) %>%
      group_by(Name, Student_ID) %>%
      summarise(
        Avg_Engagement = round(mean(score), 1),
        Main_Mood = names(sort(table(Mood), decreasing = TRUE)[1])
      ) %>%
      arrange(desc(Avg_Engagement)) %>%
      head(5)
    
    datatable(top_5, 
              options = list(dom = 't', ordering = FALSE), 
              rownames = FALSE,
              colnames = c("Student Name", "ID", "Engagement Score %", "Dominant Mood")) %>%
      formatStyle('Avg_Engagement', color = 'white', backgroundColor = '#28a745', fontWeight = 'bold')
  })
  
  output$present_count_box <- renderValueBox({
    df <- fetch_live_data()
    total_present <- if(!is.null(df)) n_distinct(df$Student_ID) else 0
    valueBox(total_present, "Total Students", icon = icon("users"), color = "blue")
  })
  
  output$engagement_score_box <- renderValueBox({
    df <- fetch_live_data()
    if(is.null(df) || nrow(df) == 0) return(valueBox("0%", "Engagement", icon = icon("bolt"), color = "black"))
    scores <- df %>% mutate(points = case_when(Mood %in% c("happy", "surprise") ~ 100, Mood == "neutral" ~ 70, Mood %in% c("sad", "angry", "fear", "disgust") ~ 30, TRUE ~ 50))
    avg_score <- round(mean(scores$points), 0)
    valueBox(paste0(avg_score, "%"), "Engagement Score", icon = icon("bolt"), color = if(avg_score >= 70) "green" else "red")
  })
  
  output$mood_summary_box <- renderValueBox({
    real_df <- fetch_live_data()
    top_mood <- if(!is.null(real_df) && nrow(real_df) > 0) names(sort(table(real_df$Mood), decreasing = TRUE)[1]) else "No Data"
    valueBox(toupper(top_mood), "Dominant Mood", icon = icon("smile"), color = "purple")
  })
  
  output$mood_chart <- renderPlot({
    real_df <- fetch_live_data()
    req(!is.null(real_df) && nrow(real_df) > 0)
    ggplot(real_df, aes(x=Mood, fill=Mood)) + geom_bar() + theme_minimal() + labs(y="Frequency")
  })
  
  output$attendance_table <- renderDT({
    datatable(fetch_live_data() %>% select(-Time_Clean), options = list(pageLength = 5))
  })
  
  output$student_selector_ui <- renderUI({
    df <- fetch_live_data()
    req(df)
    selectInput("selected_student_name", "Choose Student to Analyze:", choices = unique(df$Name))
  })
  
  output$student_pie_chart <- renderPlot({
    df <- fetch_live_data()
    req(df, input$selected_student_name)
    student_df <- df %>% filter(Name == input$selected_student_name) %>% group_by(Mood) %>% summarise(count = n()) %>% mutate(percentage = count / sum(count) * 100)
    ggplot(student_df, aes(x = "", y = count, fill = Mood)) + geom_bar(stat = "identity", width = 1, color = "white") + coord_polar("y", start = 0) + theme_void() + labs(title = paste("Emotions for:", input$selected_student_name)) + geom_text(aes(label = paste0(round(percentage, 1), "%")), position = position_stack(vjust = 0.5)) + scale_fill_brewer(palette = "Pastel1")
  })
  
  output$absent_table <- renderDT({
    present_df <- fetch_live_data()
    req(nrow(all_students_df) > 0)
    if (is.null(present_df) || nrow(present_df) == 0) {
      absent_df <- all_students_df
    } else {
      p_ids <- as.character(present_df$Student_ID)
      absent_df <- all_students_df %>% filter(!(as.character(`Student ID`) %in% p_ids))
    }
    absent_df_display <- absent_df %>% select(-contains("Photo"), -contains("Link"))
    datatable(absent_df_display, options = list(pageLength = 5, scrollX = TRUE))
  })
}

shinyApp(ui, server)