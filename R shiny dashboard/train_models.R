# ====== global bindings (hindari NOTE dari linter) ======
utils::globalVariables(c(
  "Feature","Importance","Probability","Class","BMI","Age",
  "BMI_Category","Count","Proportion","Age_Category","kable"
))

# ====== helper ======
optlib <- function(pkg) { if (requireNamespace(pkg, quietly = TRUE)) library(pkg, character.only = TRUE) }

# ====== packages (wajib) ======
library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(caret)
library(pROC)
library(randomForest)
library(e1071)
library(tidyverse)
library(tidyr)
library(openxlsx)
library(DT)
library(rlang)
library(kernlab)   # wajib utk predict SVM (svmRadial)
optlib("gridExtra")  # opsional, utk download pdf summary
# ====== assets (background & foto) ======
if (!dir.exists("www")) dir.create("www")
if (!file.exists("www/bg.png")) {
  try(download.file(
    "https://raw.githubusercontent.com/husnanalih05/FP_Datmin/main/Blue%20Lines%20World%20Diabetes%20Day%20Social%20Media%20Graphic.png",
    "www/bg.png", mode = "wb"
  ), silent = TRUE)
}
if (!file.exists("www/foto-ali.jpg")) {
  try(download.file(
    "https://raw.githubusercontent.com/husnanalih05/FP_Datmin/main/foto%20ali.jpg",
    "www/foto-ali.jpg", mode = "wb"
  ), silent = TRUE)
}

# ====== data ======
stopifnot(file.exists("diabetes.csv"))
data <- read.csv("diabetes.csv")
data$Outcome <- factor(data$Outcome, labels = c("Healthy", "Diabetes"))
data <- na.omit(data)

data_vis <- data %>%
  mutate(BMI_Category = dplyr::case_when(
    BMI < 18.5 ~ "Underweight",
    BMI >= 18.5 & BMI < 24.9 ~ "Normal",
    BMI >= 25   & BMI < 29.9 ~ "Overweight",
    BMI >= 30   & BMI < 34.9 ~ "Obesity Class I",
    BMI >= 35   & BMI < 39.9 ~ "Obesity Class II",
    BMI >= 40 ~ "Obesity Class III"
  )) %>%
  mutate(Age_Category = dplyr::case_when(
    Age < 30 ~ "Under 30",
    Age >= 30 & Age < 40 ~ "30-39",
    Age >= 40 & Age < 50 ~ "40-49",
    Age >= 50 & Age < 60 ~ "50-59",
    Age >= 60 ~ "60 and above"
  ))

# ====== UI ======
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = tagList(icon("heartbeat"), " Diabetes Data"),
    tags$li(
      class = "dropdown", style = "position: relative;",
      tags$img(
        src = "foto-ali.jpg",
        style = "width:40px;height:40px;border-radius:50%;cursor:pointer;margin:10px;",
        id = "profile-icon"
      ),
      tags$div(
        id = "popup-menu", class = "dropdown-content",
        style = "display:none; position:absolute; right:0; top:50px;
                 background:#333; color:#fff; border-radius:5px; padding:10px; z-index:999;",
        tags$a(href = "mailto:husnanalih@gmail.com",
               style = "color:#fff;text-decoration:none;display:flex;align-items:center;margin-bottom:10px;",
               tags$i(class = "fa fa-envelope", style = "margin-right:10px;"), "Email"),
        tags$a(href = "tel:+6285159560400",
               style = "color:#fff;text-decoration:none;display:flex;align-items:center;",
               tags$i(class = "fa fa-phone", style = "margin-right:10px;"), "Telepon")
      )
    )
  ),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Beranda",        tabName = "beranda",        icon = icon("house")),
      menuItem("Creator",        tabName = "about",          icon = icon("user")),
      menuItem("Database",       tabName = "database",       icon = icon("database")),
      menuItem("Visualization",  tabName = "visualization",  icon = icon("chart-bar")),
      menuItem("Classification", tabName = "classification", icon = icon("project-diagram")),
      menuItem("Prediction",     tabName = "prediction",     icon = icon("calculator"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .dropdown-content { box-shadow: 0 8px 16px rgba(0,0,0,.2); }
        .dropdown-content a:hover { background-color: #575757; }
        .bg-image {
          background-image: url('bg.png');
          background-size: cover; background-position: center center;
          height: 100vh; color: white; display:flex; align-items:center; justify-content:center; text-align:center;
        }
        .custom-text { font-family: Arial, sans-serif; font-size:64px; font-weight:bold; text-shadow:3px 3px 6px rgba(0,0,0,.7); }
        .profile-container { display:flex; flex-direction:column; align-items:center; text-align:center; }
        .circle-image { border-radius:50%; width:200px; height:200px; object-fit:cover; margin-top:20px; box-shadow:0 4px 8px rgba(0,0,0,.7); }
        .created-by,.name-text,.nrp-text { font-weight:bold; text-shadow:2px 2px 4px rgba(0,0,0,.7); }
        .created-by { font-size:24px; margin-top:10px; }
        .name-text  { font-size:32px; margin-top:10px; }
        .nrp-text   { font-size:24px; margin-top:5px; color:#FFD700; }
      ")),
      tags$script(HTML("
        $(function(){
          $('#profile-icon').on('click', function(){ $('#popup-menu').toggle(); });
          $(document).on('click', function(e){
            if (!$(e.target).closest('#profile-icon,#popup-menu').length) $('#popup-menu').hide();
          });
        });
      "))
    ),
    tabItems(
      tabItem(tabName = "beranda",
        div(class = "bg-image", div(class = "custom-text", h1("Pima Indians Diabetes Analysis")))
      ),
      tabItem(tabName = "about",
        div(class = "bg-image",
          div(class = "profile-container",
            h3(class = "created-by", "Created by"),
            img(src = "foto-ali.jpg", class = "circle-image"),
            h3(class = "name-text", "Husnan Ali Husnain"),
            h4(class = "nrp-text",  "Institute Technology Sepuluh Nopember")
          )
        )
      ),
      tabItem(tabName = "visualization",
        fluidRow(
          valueBoxOutput("total_diabetes", width = 4),
          valueBoxOutput("average_age",    width = 4),
          valueBoxOutput("average_bmi",    width = 4)
        ),
        fluidRow(
          box(title = "Select Diabetes Status", status = "info", solidHeader = TRUE, width = 12,
              selectInput("diabetes_status","Choose Status:",
                          choices = c("All","Healthy","Diabetes"), selected = "All"))
        ),
        fluidRow(
          column(6, box(title="Distribution of BMI by Diabetes Status", status="primary", solidHeader=TRUE, width=NULL, plotOutput("bmi_plot"))),
          column(6, box(title="BMI vs Age by Diabetes",                status="primary", solidHeader=TRUE, width=NULL, plotOutput("bmi_age_plot")))
        ),
        fluidRow(
          column(6, box(title="Distribution of Diabetes by BMI Category", status="primary", solidHeader=TRUE, width=NULL, plotOutput("diabetes_distribution_plot"))),
          column(6, box(title="Age Category Distribution by Diabetes Status", status="primary", solidHeader=TRUE, width=NULL, plotOutput("age_distribution_plot")))
        ),
        fluidRow(
          column(12, box(title="Diabetes Status Distribution", status="primary", solidHeader=TRUE, width=NULL, plotOutput("diabetes_status_plot")))
        )
      ),
      tabItem(tabName = "classification",
        fluidRow(
          box(title = "Model Training and Evaluation", status = "primary", solidHeader = TRUE, width = 12,
              actionButton("train_model", "Train Models"),
              tableOutput("model_results"),
              plotOutput("roc_curve")),
          box(title = "Feature Importance", status = "primary", solidHeader = TRUE, width = 12,
              plotOutput("feature_importance_plot"))
        )
      ),
      tabItem(tabName = "prediction",
        fluidRow(
          box(title = "Input Features", status = "warning", solidHeader = TRUE, width = 4,
              numericInput("Pregnancies","Pregnancies:", value = 0,   min = 0),
              numericInput("Glucose",    "Glucose:",     value = 120, min = 0),
              numericInput("BloodPressure","Blood Pressure:", value = 70, min = 0),
              numericInput("SkinThickness","Skin Thickness:", value = 20, min = 0),
              numericInput("Insulin",    "Insulin:",     value = 80,  min = 0),
              numericInput("BMI",        "BMI:",         value = 25,  min = 0),
              numericInput("DiabetesPedigreeFunction", "Diabetes Pedigree Function:", value = 0.5, min = 0),
              numericInput("Age",        "Age:",         value = 30,  min = 0),
              selectInput("model_select","Select Model:", choices = c("Random Forest","SVM","Logistic Regression")),
              actionButton("predict","Predict")),
          box(title = "Prediction Result", status = "primary", solidHeader = TRUE, width = 8,
              verbatimTextOutput("prediction_result"),
              verbatimTextOutput("model_performance"),
              plotOutput("prediction_pie_chart"))
        )
      ),
      tabItem(tabName = "database",
        fluidRow(
          box(title = "Database", status = "primary", solidHeader = TRUE, width = 12,
              actionButton("about_data_btn", label = tagList(icon("info-circle"), " About Data"), class = "btn-info"),
              actionButton("show_table",   "Data Table",   icon = icon("table")),
              actionButton("show_summary", "Data Summary", icon = icon("clipboard-list")),
              downloadButton("download_csv",   "Download CSV"),
              downloadButton("download_pdf",   "Download PDF"),
              downloadButton("download_excel", "Download Excel"),
              uiOutput("dynamic_content"))
        )
      )
    )
  )
)

# ====== SERVER ======
server <- function(input, output) {

  # container untuk model
  models <- reactiveValues(rf=NULL, svm=NULL, log=NULL, preProc=NULL)

  # --------- tombol Train: LOAD artefak (bukan training) dgn proteksi ---------
  observeEvent(input$train_model, {
    files <- c(
      "models/rf_model.rds","models/svm_model.rds","models/log_model.rds",
      "models/results.rds","models/fi.rds","models/rocs.rds","models/preprocess.rds"
    )
    missing <- files[!file.exists(files)]
    if (length(missing)) {
      showNotification(
        paste("Model files missing in server bundle:", paste(missing, collapse = ", ")),
        type = "error", duration = 10
      )
      return(NULL)
    }

    tryCatch({
      models$rf      <- readRDS("models/rf_model.rds")
      models$svm     <- readRDS("models/svm_model.rds")
      models$log     <- readRDS("models/log_model.rds")
      models$preProc <- readRDS("models/preprocess.rds")

      res  <- readRDS("models/results.rds")
      fi   <- readRDS("models/fi.rds")
      rocs <- readRDS("models/rocs.rds")

      output$model_results <- renderTable({ res })

      output$feature_importance_plot <- renderPlot({
        importance_data <- as.data.frame(fi$importance)
        importance_data$Feature <- rownames(importance_data)
        colnames(importance_data) <- c("Importance","Feature")
        ggplot(importance_data, aes(x = reorder(Feature, Importance), y = Importance)) +
          geom_bar(stat = "identity", fill = "lightblue") +
          labs(title = "Feature Importance", x = "Features", y = "Importance") +
          coord_flip() + theme_minimal()
      })

      output$roc_curve <- renderPlot({
        plot(rocs$rf,  col = "red",   main = "ROC Curves")
        lines(rocs$svm, col = "blue")
        lines(rocs$log, col = "green")
        legend("bottomright",
               legend = c("Random Forest","SVM","Logistic Regression"),
               col = c("red","blue","green"), lwd = 2)
      })

      showNotification("✅ Pre-trained models loaded.", type = "message", duration = 4)
    }, error = function(e) {
      showNotification(paste("Failed to load models:", conditionMessage(e)),
                       type = "error", duration = 10)
    })
  })

  # --------- database (summary & table) ---------
  output$data_summary <- renderTable({ as.data.frame(summary(data)) })
  output$data_table <- DT::renderDataTable({
    DT::datatable(data, options = list(
      pageLength = 10, lengthMenu = c(5,10,25,50),
      autoWidth = TRUE, scrollX = TRUE
    ))
  })
  show_content <- reactiveVal("table")
  observeEvent(input$show_table,   { show_content("table") })
  observeEvent(input$show_summary, { show_content("summary") })
  output$dynamic_content <- renderUI({
    if (show_content() == "table") dataTableOutput("data_table") else tableOutput("data_summary")
  })

  # --------- downloads ---------
  output$download_csv <- downloadHandler(
    filename = function() paste0("data_summary_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(data, file, row.names = FALSE)
  )
  output$download_pdf <- downloadHandler(
    filename = function() paste0("data_summary_", Sys.Date(), ".pdf"),
    content  = function(file) {
      sum_df <- as.data.frame(summary(data))
      pdf(file)
      if (requireNamespace("gridExtra", quietly = TRUE)) {
        grid::grid.newpage(); grid::grid.draw(gridExtra::tableGrob(sum_df))
      } else { plot.new(); text(0.5, 0.5, "gridExtra not installed on server") }
      dev.off()
    }
  )
  output$download_excel <- downloadHandler(
    filename = function() paste0("data_summary_", Sys.Date(), ".xlsx"),
    content  = function(file) openxlsx::write.xlsx(data, file)
  )

  # --------- visualization ---------
  filtered_data <- reactive({
    if (input$diabetes_status == "All") data_vis
    else dplyr::filter(data_vis, Outcome == input$diabetes_status)
  })
  output$bmi_plot <- renderPlot({
    ggplot(filtered_data(), aes(x = BMI, fill = Outcome)) +
      geom_histogram(position = "identity", bins = 30, alpha = 0.6, color = "black") +
      labs(x = "BMI", y = "Count") +
      scale_fill_manual(values = c("lightblue", "lightcoral"), labels = c("Healthy","Diabetes")) +
      theme_minimal() + theme(legend.title = element_blank())
  })
  output$bmi_age_plot <- renderPlot({
    ggplot(filtered_data(), aes(x = BMI, y = Age, color = Outcome)) +
      geom_point(size = 3, alpha = 0.6) +
      scale_color_manual(values = c("lightblue","darkblue"), labels = c("Healthy","Diabetes")) +
      labs(x = "BMI", y = "Age") +
      theme_minimal() + theme(legend.title = element_blank())
  })
  output$diabetes_distribution_plot <- renderPlot({
    bmi_dist <- filtered_data() %>%
      filter(!is.na(BMI_Category) & !is.na(Outcome)) %>%
      group_by(BMI_Category, Outcome) %>%
      summarise(Count = n(), .groups = "drop_last") %>%
      mutate(Proportion = Count / sum(Count)) %>% ungroup()
    ggplot(bmi_dist, aes(x = BMI_Category, y = Proportion, fill = Outcome)) +
      geom_bar(stat = "identity", position = "fill", width = 0.7) +
      coord_flip() +
      scale_fill_manual(values = c("darkblue","orange"), labels = c("No Diabetes","Diabetes")) +
      labs(x = "BMI Category", y = "Proportion") +
      theme_minimal() + theme(legend.title = element_blank())
  })
  output$age_distribution_plot <- renderPlot({
    age_dist <- filtered_data() %>%
      filter(!is.na(Age_Category) & !is.na(Outcome)) %>%
      group_by(Age_Category, Outcome) %>%
      summarise(Count = n(), .groups = "drop")
    ggplot(age_dist, aes(x = Age_Category, y = Count, fill = Outcome)) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_fill_manual(values = c("lightblue","lightcoral"), labels = c("Healthy","Diabetes")) +
      labs(x = "Age Category", y = "Count") +
      theme_minimal() + theme(legend.title = element_blank())
  })
  output$diabetes_status_plot <- renderPlot({
    diabetes_dist <- filtered_data() %>% group_by(Outcome) %>% summarise(Count = n(), .groups = "drop")
    ggplot(diabetes_dist, aes(x = "", y = Count, fill = Outcome)) +
      geom_bar(stat = "identity", width = 1) +
      coord_polar("y", start = 0) +
      scale_fill_manual(values = c("lightblue","lightcoral")) +
      labs(x = "", y = "") + theme_void() + theme(legend.title = element_blank())
  })

  # --------- value boxes ---------
  output$total_diabetes <- renderValueBox({
    valueBox(format(sum(data$Outcome == "Diabetes"), big.mark = ","), "Total Diabetes Cases",
             icon = icon("heartbeat"), color = "red")
  })
  output$average_age <- renderValueBox({
    valueBox(round(mean(data$Age), 2), "Average Age of Diabetes Patients",
             icon = icon("user-md"), color = "orange")
  })
  output$average_bmi <- renderValueBox({
    valueBox(round(mean(data$BMI[data$Outcome == "Diabetes"], na.rm = TRUE), 2),
             "Average BMI of Diabetes Patients", icon = icon("weight"), color = "green")
  })

  # --------- prediction ---------
  observeEvent(input$predict, {
    selected_model <- switch(input$model_select,
      "Random Forest"       = models$rf,
      "SVM"                 = models$svm,
      "Logistic Regression" = models$log
    )
    if (is.null(selected_model)) {
      output$prediction_result    <- renderText("Model not loaded yet. Click 'Train Models' to load pre-trained models.")
      output$model_performance    <- renderText("")
      output$prediction_pie_chart <- renderPlot(NULL)
      return(NULL)
    }

    input_data <- data.frame(
      Pregnancies = input$Pregnancies,
      Glucose     = input$Glucose,
      BloodPressure = input$BloodPressure,
      SkinThickness = input$SkinThickness,
      Insulin     = input$Insulin,
      BMI         = input$BMI,
      DiabetesPedigreeFunction = input$DiabetesPedigreeFunction,
      Age         = input$Age
    )
    if (!is.null(models$preProc)) input_data <- predict(models$preProc, input_data)

    prediction      <- predict(selected_model, input_data)
    prediction_prob <- predict(selected_model, input_data, type = "prob")
    pred_class      <- ifelse(prediction == "Diabetes", "Diabetes", "Healthy")

    output$prediction_result <- renderText({
      probability <- round(prediction_prob[, "Diabetes"], 3)
      conclusion <- ifelse(probability > 0.5,
        "Kesimpulan: Individu ini diprediksi memiliki risiko tinggi untuk diabetes.\nDisarankan untuk berkonsultasi dengan profesional kesehatan.",
        "Kesimpulan: Individu ini diprediksi tidak mengalami diabetes.\nNamun, tetap disarankan untuk menjaga gaya hidup sehat."
      )
      paste("Prediction: ", pred_class, "\nProbability of Diabetes: ", probability, "\n\n", conclusion)
    })

    if (!is.null(selected_model$results)) {
      mp <- selected_model$results[which.max(selected_model$results$ROC), ]
      output$model_performance <- renderText({
        paste("Model Performance for", input$model_select, ":",
              "\nAccuracy:",    round(as.numeric(mp$Accuracy), 3),
              "\nSensitivity:", round(as.numeric(mp$Sens), 3),
              "\nSpecificity:", round(as.numeric(mp$Spec), 3),
              "\nAUC:",         round(as.numeric(mp$ROC), 3))
      })
    }

    output$prediction_pie_chart <- renderPlot({
      pie_data <- data.frame(
        Class = c("Healthy","Diabetes"),
        Probability = c(prediction_prob[, "Healthy"], prediction_prob[, "Diabetes"])
      )
      ggplot(pie_data, aes(x = "", y = Probability, fill = Class)) +
        geom_bar(stat = "identity", width = 1) +
        coord_polar(theta = "y") +
        theme_void() +
        labs(title = "Prediction Probability Distribution") +
        scale_fill_manual(values = c("Healthy" = "lightblue", "Diabetes" = "pink"))
    })
  })

  # --------- modal about ---------
  observeEvent(input$about_data_btn, {
    showModal(modalDialog(
      title = "About Data", easyClose = TRUE, footer = NULL,
      p("This dataset includes various health metrics related to diabetes, including data on pregnancies, glucose levels, blood pressure, skin thickness, insulin levels, BMI, and more."),
      p("For more information on diabetes, please refer to the following article:"),
      tags$a(href = "https://www.who.int/health-topics/diabetes", "WHO - Diabetes"),
      p("Diabetes is a chronic, metabolic disease characterized by elevated levels of blood glucose, leading to severe complications if not managed properly."),
      p("This dataset aims to aid in understanding the factors associated with diabetes and improving health outcomes.")
    ))
  })
}